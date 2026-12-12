/*
 * SPDX-FileCopyrightText: Atlas Engineer LLC
 * SPDX-License-Identifier: BSD-3-Clause
 *
 * In-process CEF bridge. One UI thread runs CefRunMessageLoop. Every other
 * thread posts work onto it. Object ids are the handles Lisp holds.
 */

#include "cl-cef.h"
#include "schemes.hh"

#include "include/cef_app.h"
#include "include/cef_browser.h"
#include "include/cef_client.h"
#include "include/cef_command_handler.h"
#include "include/cef_command_line.h"
#include "include/cef_command_ids.h"
#include "include/cef_parser.h"
#include "include/cef_request_context_handler.h"
#include "include/cef_response_filter.h"
#include "include/base/cef_build.h"
#include "include/views/cef_box_layout.h"
#include "include/views/cef_browser_view.h"
#include "include/views/cef_panel.h"
#include "include/views/cef_browser_view_delegate.h"
#include "include/views/cef_window.h"
#include "include/views/cef_window_delegate.h"
#include "include/cef_shared_process_message_builder.h"
#include "include/wrapper/cef_helpers.h"
#include "include/wrapper/cef_message_router.h"

#include <algorithm>
#include <atomic>
#if defined(__x86_64__)
#include <cstdint>
#endif
#include <cmath>
#include <chrono>
#include <condition_variable>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <functional>
#include <future>
#include <memory>
#include <mutex>
#include <queue>
#include <string>
#include <string_view>
#include <sstream>
#include <thread>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

#ifndef _WIN32
#include <dirent.h>
#include <signal.h>
#include <sys/wait.h>
#include <unistd.h>
#endif
#if defined(__linux__)
#include <sys/prctl.h>
#include <X11/Xlib.h>
#include <X11/Xutil.h>
#include <X11/Xatom.h>
// X.h defines this as 0, which breaks CefCallback::Success.
#undef Success
#endif
#if defined(OS_MAC) || defined(__APPLE__)
#include <CoreGraphics/CGGeometry.h>
#include <libproc.h>
#include <objc/message.h>
#include <objc/runtime.h>
#include <sys/proc_info.h>
#endif

struct cl_cef_response {
  std::string data;
  std::string mime = "text/html";
  int status = 200;
  std::string status_text = "OK";
  std::string headers;
};

struct cl_cef_request_decision {
  int block = 0;
  std::string css;
  // Length-prefixed needle/replacement pairs. Empty when the body passes through.
  std::string replacements;
};

// SBCL leaves the invalid, overflow, and divide-by-zero traps unmasked for the
// whole process. Chromium threads inherit that and a later floating-point
// operation (the prompt's layout hit one) is delivered as SIGFPE to Lisp.
void MaskFpTraps() {
#if defined(__x86_64__)
  unsigned int mxcsr = 0;
  asm volatile("stmxcsr %0" : "=m"(mxcsr));
  mxcsr |= 0x3fu << 7;
  asm volatile("ldmxcsr %0" ::"m"(mxcsr));
  unsigned short control = 0;
  asm volatile("fnstcw %0" : "=m"(control));
  control = static_cast<unsigned short>(control | 0x3fu);
  asm volatile("fldcw %0" ::"m"(control));
#elif defined(__aarch64__)
  uint64_t fpcr = 0;
  asm volatile("mrs %0, fpcr" : "=r"(fpcr));
  fpcr &= ~uint64_t{0x9f00};
  asm volatile("msr fpcr, %0" ::"r"(fpcr));
  asm volatile("isb" ::: "memory");
#endif
}

class ClosureTask : public CefTask {
 public:
  explicit ClosureTask(std::function<void()> fn) : fn_(std::move(fn)) {}
  void Execute() override {
    MaskFpTraps();
    fn_();
  }

 private:
  std::function<void()> fn_;
  IMPLEMENT_REFCOUNTING(ClosureTask);
};

class NoopCompletion : public CefCompletionCallback {
 public:
  void OnComplete() override {}

 private:
  IMPLEMENT_REFCOUNTING(NoopCompletion);
};

// CefCallback::Continue resumes a load only when it runs on the UI thread.
void PostCefCallback(CefRefPtr<CefCallback> async, bool cancel) {
  if (!async)
    return;
  CefPostTask(TID_UI, new ClosureTask([async, cancel]() {
    if (cancel)
      async->Cancel();
    else
      async->Continue();
  }));
}

namespace {

struct UserScript {
  int id = 0;
  std::string code;
  bool at_start = false;
  bool all_frames = true;
};

struct JsWaiter {
  bool done = false;
  bool success = false;
  std::string json = "null";
  std::mutex mu;
  std::condition_variable cv;
};

class DevToolsObserver : public CefDevToolsMessageObserver {
 public:
  void Expect(int id, std::shared_ptr<JsWaiter> waiter) {
    std::lock_guard<std::mutex> lock(mu_);
    waiters_[id] = std::move(waiter);
  }

  void Cancel(int id) {
    std::lock_guard<std::mutex> lock(mu_);
    waiters_.erase(id);
  }

  void CancelAll() {
    std::unordered_map<int, std::shared_ptr<JsWaiter>> pending;
    {
      std::lock_guard<std::mutex> lock(mu_);
      pending.swap(waiters_);
    }
    for (auto& pair : pending) {
      if (pair.second) {
        {
          std::lock_guard<std::mutex> lock(pair.second->mu);
          pair.second->done = true;
          pair.second->success = false;
        }
        pair.second->cv.notify_all();
      }
    }
  }

  void OnDevToolsMethodResult(CefRefPtr<CefBrowser> browser,
                              int message_id,
                              bool success,
                              const void* result,
                              size_t result_size) override {
    (void)browser;
    std::shared_ptr<JsWaiter> waiter;
    {
      std::lock_guard<std::mutex> lock(mu_);
      auto found = waiters_.find(message_id);
      if (found == waiters_.end())
        return;
      waiter = found->second;
      waiters_.erase(found);
    }
    std::string json = "null";
    bool ok = success && Decode(result, result_size, json);
    {
      std::lock_guard<std::mutex> lock(waiter->mu);
      waiter->done = true;
      waiter->success = ok;
      waiter->json = std::move(json);
    }
    waiter->cv.notify_one();
  }

  void OnDevToolsAgentDetached(CefRefPtr<CefBrowser> browser) override {
    (void)browser;
    CancelAll();
  }

 private:
  static bool Decode(const void* result, size_t result_size, std::string& json) {
    if (!result || result_size == 0)
      return false;
    std::string text(static_cast<const char*>(result), result_size);
    CefRefPtr<CefValue> root = CefParseJSON(text, JSON_PARSER_RFC);
    if (!root || root->GetType() != VTYPE_DICTIONARY)
      return false;
    CefRefPtr<CefDictionaryValue> dict = root->GetDictionary();
    if (!dict || dict->HasKey("exceptionDetails"))
      return false;
    if (!dict->HasKey("result") || dict->GetType("result") != VTYPE_DICTIONARY)
      return false;
    CefRefPtr<CefDictionaryValue> body = dict->GetDictionary("result");
    if (!body)
      return false;
    if (body->HasKey("value")) {
      CefString written = CefWriteJSON(body->GetValue("value"), JSON_WRITER_DEFAULT);
      json = written.ToString();
      if (json.empty())
        json = "null";
      return true;
    }
    json = "null";
    return body->GetString("type") == "undefined";
  }

  std::mutex mu_;
  std::unordered_map<int, std::shared_ptr<JsWaiter>> waiters_;
  IMPLEMENT_REFCOUNTING(DevToolsObserver);
};

struct HostHash {
  using is_transparent = void;
  size_t operator()(std::string_view text) const noexcept {
    size_t hash = 1469598103934665603ull;
    for (unsigned char character : text) {
      if (character >= 'A' && character <= 'Z')
        character = static_cast<unsigned char>(character - 'A' + 'a');
      hash ^= character;
      hash *= 1099511628211ull;
    }
    return hash;
  }
};

struct HostEqual {
  using is_transparent = void;
  bool operator()(std::string_view left, std::string_view right) const noexcept {
    if (left.size() != right.size())
      return false;
    for (size_t index = 0; index < left.size(); ++index) {
      unsigned char a = static_cast<unsigned char>(left[index]);
      unsigned char b = static_cast<unsigned char>(right[index]);
      if (a >= 'A' && a <= 'Z')
        a = static_cast<unsigned char>(a - 'A' + 'a');
      if (b >= 'A' && b <= 'Z')
        b = static_cast<unsigned char>(b - 'A' + 'a');
      if (a != b)
        return false;
    }
    return true;
  }
};

using HostSet = std::unordered_set<std::string, HostHash, HostEqual>;

struct PublishedHosts {
  std::shared_ptr<const HostSet> load() const {
    std::lock_guard<std::mutex> lock(mu_);
    return hosts_;
  }

  void store(std::shared_ptr<const HostSet> hosts) {
    std::lock_guard<std::mutex> lock(mu_);
    hosts_ = std::move(hosts);
  }

 private:
  mutable std::mutex mu_;
  std::shared_ptr<const HostSet> hosts_;
};

struct ViewRecord {
  std::string opener_instance;
  int id = 0;
  CefRefPtr<CefBrowserView> widget;
  CefRefPtr<CefBrowser> browser;
  CefRefPtr<CefRequestContext> context;
  CefRefPtr<DevToolsObserver> devtools_observer;
  CefRefPtr<CefRegistration> devtools_registration;
  std::vector<std::function<void(CefRefPtr<CefBrowser>)>> pending;
  std::string title;
  std::string user_agent;
  std::string proxy;
  bool focused = false;
  std::atomic<bool> images{true};
  PublishedHosts blocked_hosts;
  bool muted = false;
  int x = 0;
  int y = 0;
  int width = 0;
  int height = 0;
  // A bar view keeps this height. The page view stays flexible and fills
  // whatever the bars do not use. Browser views otherwise prefer a window-sized
  // rectangle, which is why the status text (sized in vh) became huge.
  bool bar = false;
  // Status, message, and prompt documents are about:blank. The page context
  // remembers a zoom for that URL, and every about:blank view inherits it.
  // Those views share one context of their own. An in-memory profile is another
  // name for the page profile's theme service, and the window observer is
  // added to that service again.
  bool isolated = false;
  bool transparent_background = false;
  cef_color_t background_color = 0;
  int window_id = 0;
  int bar_height = 0;
  bool flex_set = false;
  int content_slot = 0;
  int side_width = 0;
  bool insets_applied = false;
  int inset_top = 0;
  int inset_left = 0;
  int inset_bottom = 0;
  int inset_right = 0;
  int corner_radius = 0;
  int background_blur = 0;
  bool safe_area_applied = false;
  int safe_top = 0;
  int safe_left = 0;
  int safe_bottom = 0;
  int safe_right = 0;
  // Set while this view is being destroyed. DoClose uses it to close the
  // browser without also closing the window that hosts the other views.
  bool destroying = false;
  // CloseBrowser has been asked. A later turn must not drop the view out
  // from under that close.
  bool close_started = false;
  int cookie_policy = 0;
  int next_script_id = 1;
  int next_css_id = 1;
  int devtools_message_id = 0;
  std::vector<UserScript> scripts;
  std::unordered_map<std::string, std::string> css;
};

struct WindowRecord {
  int id = 0;
  CefRefPtr<CefWindow> window;
  CefRefPtr<CefWindowDelegate> delegate;
  CefRefPtr<CefBoxLayout> layout;
  CefRefPtr<CefPanel> content;
  CefRefPtr<CefBoxLayout> content_layout;
  int page_view_id = 0;
  std::vector<int> left_view_ids;
  std::vector<int> right_view_ids;
  std::vector<int> bar_view_ids;
  CefRefPtr<CefPanel> matte;
  bool frame_enabled = false;
  int frame_top = 12;
  int frame_left = 12;
  int frame_bottom = 0;
  int frame_right = 12;
  int frame_radius = 6;
  int frame_blur = 24;
  cef_color_t frame_tint_color = 0;
  cef_color_t frame_border_color = 0;
  bool laying_out = false;
  int width = 1600;
  int height = 1200;
  std::string title;
  std::string instance;
  bool allow_close = false;
};

std::mutex g_mu;
int g_next_id = 1;
std::unordered_map<int, std::shared_ptr<ViewRecord>> g_views;
std::unordered_map<int, std::shared_ptr<WindowRecord>> g_windows;
std::unordered_map<int, int> g_browser_to_view;
std::unordered_map<uint32_t, CefRefPtr<CefDownloadItemCallback>> g_download_callbacks;
std::string g_download_directory;
CefRefPtr<CefMenuModel> g_menu;
std::atomic<cl_cef_event_callback> g_event_cb{nullptr};
std::atomic<cl_cef_scheme_callback> g_scheme_cb{nullptr};
// Names registered with the global request context. An isolated context does
// not inherit those factories, so a panel view would fail every lisp: fetch.
std::vector<std::string> g_scheme_names;
std::string g_root_cache_path;
CefRefPtr<CefRequestContext> g_panel_context;
std::atomic<bool> g_initialized{false};
std::atomic<cef_color_t> g_background_color{0};
std::atomic<bool> g_quitting{false};
std::atomic<bool> g_loop_done{false};
// Browsers still alive. Released on the UI thread, before CefShutdown.
std::mutex g_browser_mu;
std::vector<CefRefPtr<CefBrowser>> g_browsers;
// True while CloseBrowser is running, so a synchronous OnBeforeClose does not
// quit the message loop before the rest of the browsers are closed.
bool g_closing_browsers = false;

// Scheme handlers are entered on CEF's IO thread, which is not a Lisp thread.
// The request is queued and continued later. Waiting here blocks every other
// load, including adblock decisions, because they share that thread.
struct SchemeJob {
  std::string scheme;
  std::string url;
  cl_cef_response response;
  std::promise<void> done;
  std::mutex mu;
  CefRefPtr<CefCallback> async;
};

std::mutex g_scheme_mu;
std::condition_variable g_scheme_cv;
std::queue<std::shared_ptr<SchemeJob>> g_scheme_queue;
std::atomic<bool> g_scheme_stop{false};

// Adblock decisions also run on a Lisp thread. The IO thread cannot enter SBCL.
struct RequestJob {
  std::string url;
  std::string document_url;
  std::string type;
  uint64_t id = 0;
  cl_cef_request_decision decision;
  std::promise<void> done;
  // Set for resource loads. Continue or Cancel is called on the IO thread.
  CefRefPtr<CefCallback> async;
  std::atomic<bool> settled{false};
};

std::mutex g_request_mu;
std::condition_variable g_request_cv;
std::queue<std::shared_ptr<RequestJob>> g_request_queue;
std::atomic<bool> g_request_stop{false};
std::atomic<cl_cef_request_callback> g_request_cb{nullptr};

std::mutex g_cosmetic_mu;
std::unordered_map<std::string, std::shared_ptr<const std::string>> g_cosmetic_by_url;
std::unordered_map<std::string, std::shared_ptr<const std::string>> g_cosmetic_by_host;
std::unordered_map<std::size_t, std::vector<std::shared_ptr<const std::string>>> g_cosmetic_intern;

std::vector<std::string> g_args;
std::vector<char*> g_argv;

void PostUI(std::function<void()> fn) {
  if (CefCurrentlyOn(TID_UI)) {
    MaskFpTraps();
    fn();
  } else {
    CefPostTask(TID_UI, new ClosureTask(std::move(fn)));
  }
}

template <typename F>
auto CallUI(F&& fn) -> decltype(fn()) {
  using R = decltype(fn());
  if (CefCurrentlyOn(TID_UI)) {
    MaskFpTraps();
    return fn();
  }
  auto promise = std::make_shared<std::promise<R>>();
  CefPostTask(TID_UI, new ClosureTask([promise, fn = std::function<R()>(std::forward<F>(fn))]() {
                try {
                  if constexpr (std::is_void_v<R>) {
                    fn();
                    promise->set_value();
                  } else {
                    promise->set_value(fn());
                  }
                } catch (...) {
                  promise->set_exception(std::current_exception());
                }
              }));
  return promise->get_future().get();
}

char* Dup(const std::string& text) {
  char* copy = static_cast<char*>(std::malloc(text.size() + 1));
  if (!copy)
    return nullptr;
  std::memcpy(copy, text.data(), text.size() + 1);
  return copy;
}

std::string JsonEscape(const std::string& text) {
  std::string out;
  out.reserve(text.size() + 8);
  for (unsigned char character : text) {
    switch (character) {
      case '"': out += "\\\""; break;
      case '\\': out += "\\\\"; break;
      case '\n': out += "\\n"; break;
      case '\r': out += "\\r"; break;
      case '\t': out += "\\t"; break;
      default:
        if (character < 0x20) {
          char buffer[8];
          std::snprintf(buffer, sizeof buffer, "\\u%04x", character);
          out += buffer;
        } else {
          out += static_cast<char>(character);
        }
    }
  }
  return out;
}

std::string JsonString(const std::string& text) {
  return "\"" + JsonEscape(text) + "\"";
}

int Emit(int object_id, const std::string& json) {
  cl_cef_event_callback callback = g_event_cb.load();
  if (!callback)
    return 0;
  return callback(object_id, json.c_str());
}

std::shared_ptr<ViewRecord> FindView(int id) {
  std::lock_guard<std::mutex> lock(g_mu);
  auto found = g_views.find(id);
  return found == g_views.end() ? nullptr : found->second;
}

bool BrowserBelongsToView(const std::shared_ptr<ViewRecord>& view,
                          CefRefPtr<CefBrowser> browser) {
  return !view || !view->browser || !browser || view->browser->IsSame(browser);
}

// Release the native view. The CefBrowserView has to outlive its browser:
// dropping it while the browser is still closing runs ~CefViewView, which
// CHECKs on the UI thread. Call this from OnBrowserDestroyed, after close.
void RemoveIsolatedViewCaches(const std::string& root_cache_path) {
  if (root_cache_path.empty())
    return;
  std::error_code error;
  for (const auto& entry : std::filesystem::directory_iterator(root_cache_path, error)) {
    if (!entry.is_directory(error))
      continue;
    std::string name = entry.path().filename().string();
    if (name.size() <= 5 || name.compare(0, 5, "view-") != 0)
      continue;
    bool all_digits = true;
    for (size_t i = 5; i < name.size(); ++i) {
      if (name[i] < '0' || name[i] > '9') {
        all_digits = false;
        break;
      }
    }
    if (all_digits) {
      std::error_code remove_error;
      std::filesystem::remove_all(entry.path(), remove_error);
    }
  }
}

void DropView(const std::shared_ptr<ViewRecord>& record) {
  if (!record)
    return;
  {
    std::lock_guard<std::mutex> lock(g_mu);
    auto found = g_views.find(record->id);
    if (found == g_views.end() || found->second.get() != record.get())
      return;
    g_views.erase(found);
  }
  record->pending.clear();
  record->browser = nullptr;
  if (record->devtools_observer)
    record->devtools_observer->CancelAll();
  record->devtools_registration = nullptr;
  record->devtools_observer = nullptr;
  record->widget = nullptr;
  record->context = nullptr;
}

std::shared_ptr<WindowRecord> FindWindow(int id) {
  std::lock_guard<std::mutex> lock(g_mu);
  auto found = g_windows.find(id);
  return found == g_windows.end() ? nullptr : found->second;
}

int AllocateId() {
  std::lock_guard<std::mutex> lock(g_mu);
  return g_next_id++;
}

void WithBrowser(const std::shared_ptr<ViewRecord>& view,
                 const std::function<void(CefRefPtr<CefBrowser>)>& fn) {
  // A view being destroyed must not queue work that runs against a browser
  // that is about to close.
  if (!view || view->destroying)
    return;
  if (view->browser)
    fn(view->browser);
  else
    view->pending.push_back(fn);
}

std::string Base64(const std::string& input) {
  static const char table[] =
      "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
  std::string out;
  out.reserve(((input.size() + 2) / 3) * 4);
  unsigned value = 0;
  int bits = -6;
  for (unsigned char character : input) {
    value = (value << 8) + character;
    bits += 8;
    while (bits >= 0) {
      out.push_back(table[(value >> bits) & 0x3f]);
      bits -= 6;
    }
  }
  if (bits > -6)
    out.push_back(table[((value << 8) >> (bits + 8)) & 0x3f]);
  while (out.size() % 4)
    out.push_back('=');
  return out;
}

double FactorToLevel(double factor) {
  if (!(factor > 0.0))
    return 0.0;
  return std::log(factor) / std::log(1.2);
}

double LevelToFactor(double level) {
  return std::pow(1.2, level);
}

void ApplyCss(CefRefPtr<CefFrame> frame, const std::string& key, const std::string& css) {
  if (!frame)
    return;
  const char separator = '\x1e';
  auto split = css.find(separator);
  std::string style = split == std::string::npos ? css : css.substr(0, split);
  std::string script = split == std::string::npos ? std::string() : css.substr(split + 1);
  if (!script.empty())
    frame->ExecuteJavaScript(script, frame->GetURL(), 0);
  if (style.empty())
    return;
  std::string inject =
      "(()=>{var id=" + JsonString(key) +
      ";var node=document.getElementById(id);"
      "if(!node){node=document.createElement('style');node.id=id;"
      "(document.head||document.documentElement).appendChild(node);}"
      "node.textContent=" + JsonString(style) + ";})()";
  frame->ExecuteJavaScript(inject, frame->GetURL(), 0);
}

void ApplyScripts(const std::shared_ptr<ViewRecord>& view,
                  CefRefPtr<CefFrame> frame,
                  bool at_start) {
  if (!view || !frame)
    return;
  for (const auto& script : view->scripts) {
    if (script.at_start != at_start)
      continue;
    if (!script.all_frames && !frame->IsMain())
      continue;
    frame->ExecuteJavaScript(script.code, frame->GetURL(), 0);
  }
  if (at_start && frame->IsMain()) {
    for (const auto& entry : view->css)
      ApplyCss(frame, entry.first, entry.second);
  }
}

void SetProxyPreference(CefRefPtr<CefRequestContext> context,
                        const std::string& server,
                        const std::string& bypass) {
  if (!context)
    return;
  CefRefPtr<CefDictionaryValue> proxy = CefDictionaryValue::Create();
  if (server.empty()) {
    proxy->SetString("mode", "direct");
  } else {
    proxy->SetString("mode", "fixed_servers");
    proxy->SetString("server", server);
    if (!bypass.empty())
      proxy->SetString("bypass_list", bypass);
  }
  CefRefPtr<CefValue> value = CefValue::Create();
  value->SetDictionary(proxy);
  CefString error;
  context->SetPreference("proxy", value, error);
}

void SetCookiePreference(CefRefPtr<CefRequestContext> context, int policy) {
  if (!context)
    return;
  // Replacing the whole dictionary drops the other content settings. Chromium
  // then reads those missing entries as strings and faults.
  CefRefPtr<CefValue> existing =
      context->GetPreference("profile.default_content_setting_values");
  CefRefPtr<CefDictionaryValue> content;
  if (existing && existing->GetType() == VTYPE_DICTIONARY && existing->GetDictionary())
    content = existing->GetDictionary()->Copy(false);
  else
    content = CefDictionaryValue::Create();
  // Content setting 1 is allow, 2 is block. Third-party blocking is separate.
  content->SetInt("cookies", policy == 1 ? 2 : 1);
  CefRefPtr<CefValue> content_value = CefValue::Create();
  content_value->SetDictionary(content);
  CefString error;
  context->SetPreference("profile.default_content_setting_values", content_value, error);
  CefRefPtr<CefValue> third_party = CefValue::Create();
  third_party->SetBool(policy == 2);
  context->SetPreference("profile.block_third_party_cookies", third_party, error);
}

class SchemeHandler : public CefResourceHandler {
 public:
  explicit SchemeHandler(std::string scheme) : scheme_(std::move(scheme)) {}

  bool Open(CefRefPtr<CefRequest> request,
            bool& handle_request,
            CefRefPtr<CefCallback> callback) override {
    if (!request || !callback) {
      handle_request = true;
      return false;
    }
    // No Lisp handler yet. Answer an empty document, matching the previous
    // synchronous path, instead of failing the navigation.
    if (!g_scheme_cb.load()) {
      handle_request = true;
      return true;
    }
    auto job = std::make_shared<SchemeJob>();
    job->scheme = scheme_;
    job->url = request->GetURL().ToString();
    job->async = callback;
    // Publish the job before queueing it. The pump can finish and CEF can ask
    // for headers as soon as the continuation runs.
    job_ = job;
    {
      std::lock_guard<std::mutex> lock(g_scheme_mu);
      if (g_scheme_stop.load()) {
        handle_request = true;
        return false;
      }
      g_scheme_queue.push(job);
    }
    g_scheme_cv.notify_one();
    handle_request = false;
    return true;
  }

  void GetResponseHeaders(CefRefPtr<CefResponse> response,
                          int64_t& response_length,
                          CefString& redirect_url) override {
    (void)redirect_url;
    TakeResponse();
    if (response) {
      response->SetStatus(status_);
      response->SetStatusText(status_text_);
      // SetMimeType rejects parameters. "text/html;charset=utf-8" is not HTML
      // to Chromium, so the tags are drawn as text.
      std::string mime = mime_;
      std::string charset;
      std::size_t semi = mime.find(';');
      if (semi != std::string::npos) {
        std::string params = mime.substr(semi + 1);
        mime.resize(semi);
        const std::string key = "charset=";
        std::size_t at = params.find(key);
        if (at != std::string::npos) {
          charset = params.substr(at + key.size());
          std::size_t end = charset.find_first_of(" ;");
          if (end != std::string::npos)
            charset.resize(end);
        }
      }
      while (!mime.empty() && mime.back() == ' ')
        mime.pop_back();
      response->SetMimeType(mime.empty() ? "text/html" : mime);
      if (charset.empty() && (mime.rfind("text/", 0) == 0 || mime == "application/javascript" ||
                              mime == "application/json"))
        charset = "utf-8";
      if (!charset.empty())
        response->SetCharset(charset);
      std::size_t start = 0;
      while (start < headers_.size()) {
        std::size_t end = headers_.find('\n', start);
        if (end == std::string::npos)
          end = headers_.size();
        std::string line = headers_.substr(start, end - start);
        if (!line.empty() && line.back() == '\r')
          line.pop_back();
        std::size_t colon = line.find(':');
        if (colon != std::string::npos) {
          std::string name = line.substr(0, colon);
          std::string value = line.substr(colon + 1);
          if (!value.empty() && value.front() == ' ')
            value.erase(value.begin());
          response->SetHeaderByName(name, value, true);
        }
        start = end + 1;
      }
    }
    response_length = static_cast<int64_t>(data_.size());
  }

  bool Read(void* data_out,
            int bytes_to_read,
            int& bytes_read,
            CefRefPtr<CefResourceReadCallback> callback) override {
    (void)callback;
    if (offset_ >= data_.size()) {
      bytes_read = 0;
      return false;
    }
    std::size_t remaining = data_.size() - offset_;
    std::size_t count = static_cast<std::size_t>(bytes_to_read) < remaining
                            ? static_cast<std::size_t>(bytes_to_read)
                            : remaining;
    std::memcpy(data_out, data_.data() + offset_, count);
    offset_ += count;
    bytes_read = static_cast<int>(count);
    return true;
  }

  void Cancel() override {}

  void TakeResponse() {
    if (!job_)
      return;
    // The pump writes the body, then unlocks this mutex, then continues the
    // request. Locking here makes those writes visible.
    std::lock_guard<std::mutex> lock(job_->mu);
    data_ = job_->response.data;
    mime_ = job_->response.mime.empty() ? "text/html" : job_->response.mime;
    status_ = job_->response.status > 0 ? job_->response.status : 200;
    status_text_ = job_->response.status_text.empty() ? "OK" : job_->response.status_text;
    headers_ = job_->response.headers;
  }

 private:
  std::string scheme_;
  std::shared_ptr<SchemeJob> job_;
  std::string data_;
  std::string mime_;
  std::string status_text_;
  std::string headers_;
  int status_ = 200;
  std::size_t offset_ = 0;
  IMPLEMENT_REFCOUNTING(SchemeHandler);
};

class SchemeFactory : public CefSchemeHandlerFactory {
 public:
  explicit SchemeFactory(std::string scheme) : scheme_(std::move(scheme)) {}

  CefRefPtr<CefResourceHandler> Create(CefRefPtr<CefBrowser> browser,
                                       CefRefPtr<CefFrame> frame,
                                       const CefString& scheme_name,
                                       CefRefPtr<CefRequest> request) override {
    (void)browser;
    (void)frame;
    (void)scheme_name;
    (void)request;
    return new SchemeHandler(scheme_);
  }

 private:
  std::string scheme_;
  IMPLEMENT_REFCOUNTING(SchemeFactory);
};

// CONTEXT null registers on the global request context. A panel view passes
// its own context: that context starts empty, and CefRegisterSchemeHandlerFactory
// only fills the global one.
void RegisterSchemeFactories(CefRefPtr<CefRequestContext> context) {
  for (const auto& name : g_scheme_names) {
    if (context)
      context->RegisterSchemeHandlerFactory(name, "", new SchemeFactory(name));
    else
      CefRegisterSchemeHandlerFactory(name, "", new SchemeFactory(name));
  }
}

class ViewContextHandler : public CefRequestContextHandler {
 public:
  ViewContextHandler(std::shared_ptr<ViewRecord> record,
                     std::string url,
                     cef_runtime_style_t style,
                     std::shared_ptr<std::promise<void>> done)
      : record_(std::move(record)),
        url_(std::move(url)),
        style_(style),
        done_(std::move(done)) {}

  void OnRequestContextInitialized(CefRefPtr<CefRequestContext> context) override;
  void Fail() { Finish(); }

 private:
  void Finish();

  std::shared_ptr<ViewRecord> record_;
  std::string url_;
  cef_runtime_style_t style_;
  std::shared_ptr<std::promise<void>> done_;
  std::atomic<bool> finished_{false};
  IMPLEMENT_REFCOUNTING(ViewContextHandler);
};

void FocusView(const std::shared_ptr<ViewRecord>& record) {
  if (!record || !record->widget || record->destroying)
    return;
  CefRefPtr<CefWindow> window = record->widget->GetWindow();
  if (!window)
    return;
  if (!window->IsActive())
    window->Activate();
  record->widget->SetFocusable(true);
  record->widget->RequestFocus();
  CefRefPtr<CefBrowser> browser =
      record->browser ? record->browser : record->widget->GetBrowser();
  if (browser && browser->GetHost())
    browser->GetHost()->SetFocus(true);
}

class QueryHandler : public CefMessageRouterBrowserSide::Handler {
 public:
  enum class Focus { Document, Control, RichEditor };

  explicit QueryHandler(int view_id) : view_id_(view_id) {}

  Focus FocusedTarget(CefRefPtr<CefBrowser> browser) const {
    auto frame = focused_frames_.empty() ? nullptr : browser->GetFocusedFrame();
    if (frame) {
      auto entry = focused_frames_.find(frame->GetIdentifier().ToString());
      if (entry != focused_frames_.end())
        return entry->second;
    }
    return Focus::Document;
  }

  void ForgetFocus(CefRefPtr<CefFrame> frame) {
    focused_frames_.erase(frame->GetIdentifier().ToString());
  }

  bool OnQuery(CefRefPtr<CefBrowser> browser,
               CefRefPtr<CefFrame> frame,
               int64_t query_id,
               const CefString& request,
               bool persistent,
               CefRefPtr<Callback> callback) override {
    (void)query_id;
    (void)persistent;
    (void)browser;
    Handle(frame, request.ToString());
    if (callback)
      callback->Success("");
    return true;
  }

 private:
  static bool Flag(CefRefPtr<CefDictionaryValue> dict, const char* key) {
    return dict && dict->HasKey(key) && dict->GetBool(key);
  }

  static double Number(CefRefPtr<CefDictionaryValue> dict, const char* key) {
    if (!dict || !dict->HasKey(key))
      return 0;
    if (dict->GetType(key) == VTYPE_INT)
      return dict->GetInt(key);
    if (dict->GetType(key) == VTYPE_DOUBLE)
      return dict->GetDouble(key);
    return 0;
  }

  static std::string Text(CefRefPtr<CefDictionaryValue> dict, const char* key) {
    if (!dict || !dict->HasKey(key) || dict->GetType(key) != VTYPE_STRING)
      return {};
    return dict->GetString(key).ToString();
  }

  void Handle(CefRefPtr<CefFrame> frame, const std::string& request) {
    CefRefPtr<CefValue> root = CefParseJSON(request, JSON_PARSER_RFC);
    if (!root || root->GetType() != VTYPE_DICTIONARY)
      return;
    CefRefPtr<CefDictionaryValue> dict = root->GetDictionary();
    std::string kind = dict->GetString("kind").ToString();
    if (kind == "input-focus" && frame) {
      if (Flag(dict, "editable"))
        focused_frames_[frame->GetIdentifier().ToString()] = Focus::RichEditor;
      else if (Flag(dict, "control"))
        focused_frames_[frame->GetIdentifier().ToString()] = Focus::Control;
      else
        ForgetFocus(frame);
      return;
    }
    std::string mods =
        std::string(",\"shift\":") + (Flag(dict, "shift") ? "true" : "false") +
        ",\"control\":" + (Flag(dict, "control") ? "true" : "false") +
        ",\"alt\":" + (Flag(dict, "alt") ? "true" : "false") +
        ",\"meta\":" + (Flag(dict, "meta") ? "true" : "false") + "}";
    if (kind == "button") {
      int button = dict->GetInt("button") + 1;
      // Click targets in the status bar. Empty when the page has no marker.
      std::string marked;
      std::string action = Text(dict, "action");
      std::string aux = Text(dict, "aux");
      if (!action.empty())
        marked += ",\"action\":" + JsonString(action);
      if (!aux.empty())
        marked += ",\"aux\":" + JsonString(aux);
      Emit(view_id_,
           "{\"event\":\"button-press\",\"button\":" + std::to_string(button) + marked + mods);
    } else if (kind == "wheel") {
      double dx = Number(dict, "dx");
      double dy = Number(dict, "dy");
      int button = 0;
      if (dy > 0)
        button = 5;
      else if (dy < 0)
        button = 4;
      else if (dx > 0)
        button = 7;
      else if (dx < 0)
        button = 6;
      if (button)
        Emit(view_id_,
             "{\"event\":\"scroll\",\"button\":" + std::to_string(button) + mods);
    } else if (kind == "hover") {
      Emit(view_id_,
           "{\"event\":\"hover\",\"url\":" + JsonString(dict->GetString("url").ToString()) + "}");
    }
  }

  int view_id_;
  std::unordered_map<std::string, Focus> focused_frames_;
};

std::string HostOf(const std::string& url) {
  auto scheme = url.find("://");
  std::size_t start = scheme == std::string::npos ? 0 : scheme + 3;
  auto end = url.find_first_of("/?#", start);
  auto at = url.find('@', start);
  if (at != std::string::npos && (end == std::string::npos || at < end))
    start = at + 1;
  if (end == std::string::npos)
    end = url.size();
  auto colon = url.find(':', start);
  if (colon != std::string::npos && colon < end)
    end = colon;
  std::string host = url.substr(start, end - start);
  if (!host.empty() && host.front() == '[') {
    auto close = host.find(']');
    if (close != std::string::npos)
      host = host.substr(1, close - 1);
  }
  for (char& character : host)
    character = static_cast<char>(std::tolower(static_cast<unsigned char>(character)));
  return host;
}

std::string UrlKey(const std::string& url) {
  auto hash = url.find('#');
  std::string key = hash == std::string::npos ? url : url.substr(0, hash);
  for (char& character : key)
    character = static_cast<char>(std::tolower(static_cast<unsigned char>(character)));
  return key;
}

const char* ResourceTypeName(cef_resource_type_t type) {
  switch (type) {
    case RT_MAIN_FRAME:
      return "document";
    case RT_SUB_FRAME:
      return "subdocument";
    case RT_STYLESHEET:
      return "stylesheet";
    case RT_SCRIPT:
      return "script";
    case RT_IMAGE:
    case RT_FAVICON:
      return "image";
    case RT_FONT_RESOURCE:
      return "font";
    case RT_OBJECT:
    case RT_PLUGIN_RESOURCE:
      return "object";
    case RT_MEDIA:
      return "media";
    case RT_XHR:
      return "xmlhttprequest";
    case RT_PING:
      return "ping";
    default:
      return "other";
  }
}

std::string DocumentUrl(CefRefPtr<CefRequest> request, CefRefPtr<CefFrame> frame) {
  if (!request)
    return {};
  if (request->GetResourceType() == RT_MAIN_FRAME)
    return request->GetURL().ToString();
  if (request->GetResourceType() == RT_SUB_FRAME && frame) {
    auto parent = frame->GetParent();
    if (parent) {
      std::string url = parent->GetURL().ToString();
      if (!url.empty())
        return url;
    }
  }
  if (frame) {
    std::string url = frame->GetURL().ToString();
    if (!url.empty() && url != "about:blank")
      return url;
  }
  return request->GetURL().ToString();
}

std::shared_ptr<const std::string> InternCosmetic(const std::string& css) {
  std::size_t hash = std::hash<std::string>{}(css);
  auto& bucket = g_cosmetic_intern[hash];
  for (const auto& entry : bucket) {
    if (*entry == css)
      return entry;
  }
  auto shared = std::make_shared<const std::string>(css);
  bucket.push_back(shared);
  return shared;
}

void RememberCosmetic(const std::string& url, const std::string& css) {
  std::lock_guard<std::mutex> lock(g_cosmetic_mu);
  auto shared = InternCosmetic(css);
  g_cosmetic_by_url[UrlKey(url)] = shared;
  std::string host = HostOf(url);
  if (!host.empty())
    g_cosmetic_by_host[host] = shared;
}

std::string CosmeticFor(const std::string& url) {
  std::lock_guard<std::mutex> lock(g_cosmetic_mu);
  auto exact = g_cosmetic_by_url.find(UrlKey(url));
  if (exact != g_cosmetic_by_url.end() && exact->second)
    return *exact->second;
  auto fallback = g_cosmetic_by_host.find(HostOf(url));
  if (fallback != g_cosmetic_by_host.end() && fallback->second)
    return *fallback->second;
  return {};
}

void ResetCosmetic() {
  std::lock_guard<std::mutex> lock(g_cosmetic_mu);
  g_cosmetic_by_url.clear();
  g_cosmetic_by_host.clear();
  g_cosmetic_intern.clear();
}

// CEF's own async resource test resumes CefCallback on the UI thread. Calling
// Continue from the Lisp thread, or from a raw std::thread, never starts the
// load. ClosureTask also masks the FP traps SBCL leaves on.
void ResumeCallback(const CefRefPtr<CefCallback>& async, bool block) {
  PostCefCallback(async, block);
}

// Encoded substitutions, keyed by CefRequest::GetIdentifier. Parsed when the
// response headers arrive. Defined up here because FinishRequest runs first.
std::mutex g_replace_mu;
std::unordered_map<uint64_t, std::string> g_replace_text;

void RememberReplacements(uint64_t id, const std::string& text) {
  if (id == 0 || text.empty())
    return;
  std::lock_guard<std::mutex> lock(g_replace_mu);
  if (g_replace_text.size() > 2048)
    g_replace_text.clear();
  g_replace_text[id] = text;
}

std::string ReplacementsText(uint64_t id) {
  std::lock_guard<std::mutex> lock(g_replace_mu);
  auto found = g_replace_text.find(id);
  if (found == g_replace_text.end())
    return {};
  return found->second;
}

void ForgetReplacements(uint64_t id) {
  std::lock_guard<std::mutex> lock(g_replace_mu);
  g_replace_text.erase(id);
}

void FinishRequest(const std::shared_ptr<RequestJob>& job) {
  if (!job || job->settled.exchange(true))
    return;
  bool block = job->decision.block != 0;
  // The response filter runs after Continue, so the substitutions have to be
  // recorded first. A blocked request has no body to rewrite.
  if (!block)
    RememberReplacements(job->id, job->decision.replacements);
  // Resume the load before any further work. A throw while storing CSS must
  // not leave the request parked in OnBeforeResourceLoad.
  ResumeCallback(job->async, block);
  if (!block && (job->type == "document" || job->type == "subdocument"))
    RememberCosmetic(job->url, job->decision.css);
}

void ArmRequestTimeout(const std::shared_ptr<RequestJob>& job) {
  if (!job || !job->async)
    return;
  std::thread([job]() {
    std::this_thread::sleep_for(std::chrono::seconds(2));
    if (job->settled.exchange(true))
      return;
    ResumeCallback(job->async, false);
  }).detach();
}

std::string_view UrlHost(std::string_view url) {
  size_t start = 0;
  if (url.size() >= 8 && url.compare(0, 8, "https://") == 0)
    start = 8;
  else if (url.size() >= 7 && url.compare(0, 7, "http://") == 0)
    start = 7;
  else
    return {};
  size_t end = url.find_first_of("/?#", start);
  if (end == std::string_view::npos)
    end = url.size();
  size_t at = url.rfind('@', end == 0 ? 0 : end - 1);
  if (at != std::string_view::npos && at >= start)
    start = at + 1;
  if (start >= end)
    return {};
  std::string_view host = url.substr(start, end - start);
  if (!host.empty() && host.front() == '[') {
    size_t close = host.find(']');
    if (close == std::string_view::npos)
      return {};
    host = host.substr(1, close - 1);
  } else {
    size_t colon = host.find(':');
    if (colon != std::string_view::npos && host.find(':', colon + 1) == std::string_view::npos)
      host = host.substr(0, colon);
  }
  while (!host.empty() && host.back() == '.')
    host.remove_suffix(1);
  return host;
}

bool HostBlocked(const HostSet& hosts, std::string_view url) {
  std::string_view host = UrlHost(url);
  return !host.empty() && hosts.find(host) != hosts.end();
}

std::shared_ptr<const HostSet> ParseBlockedHosts(const char* text) {
  if (!text || !*text)
    return nullptr;
  auto hosts = std::make_shared<HostSet>();
  std::string_view input(text);
  size_t start = 0;
  while (start <= input.size()) {
    size_t end = input.find('\n', start);
    if (end == std::string_view::npos)
      end = input.size();
    std::string_view line = input.substr(start, end - start);
    while (!line.empty() &&
           (line.front() == ' ' || line.front() == '\t' || line.front() == '\r'))
      line.remove_prefix(1);
    while (!line.empty() &&
           (line.back() == ' ' || line.back() == '\t' || line.back() == '\r'))
      line.remove_suffix(1);
    if (!line.empty() && line.front() == '[') {
      line.remove_prefix(1);
      size_t close = line.find(']');
      if (close != std::string_view::npos)
        line = line.substr(0, close);
    } else {
      size_t colon = line.find(':');
      if (colon != std::string_view::npos && line.find(':', colon + 1) == std::string_view::npos)
        line = line.substr(0, colon);
    }
    while (!line.empty() && line.back() == '.')
      line.remove_suffix(1);
    if (!line.empty()) {
      std::string key;
      key.reserve(line.size());
      for (unsigned char character : line) {
        if (character >= 'A' && character <= 'Z')
          character = static_cast<unsigned char>(character - 'A' + 'a');
        key.push_back(static_cast<char>(character));
      }
      hosts->insert(std::move(key));
    }
    if (end == input.size())
      break;
    start = end + 1;
  }
  if (hosts->empty())
    return nullptr;
  return hosts;
}

bool HttpUrl(const std::string& url) {
  return url.compare(0, 7, "http://") == 0 ||
         (url.size() >= 8 && url.compare(0, 8, "https://") == 0);
}

// Literal substitutions for one response. YouTube's pre-roll keys are short,
// so a request holds only a handful of these.
struct BodyReplacement {
  std::string from;
  std::string to;
};

std::vector<BodyReplacement> ParseReplacements(const std::string& text) {
  std::vector<BodyReplacement> out;
  if (text.empty())
    return out;
  size_t index = 0;
  auto read_line = [&](std::string* line) -> bool {
    if (index >= text.size())
      return false;
    size_t end = text.find('\n', index);
    if (end == std::string::npos)
      return false;
    *line = text.substr(index, end - index);
    index = end + 1;
    return true;
  };
  auto read_bytes = [&](size_t size, std::string* bytes) -> bool {
    if (size > text.size() - index)
      return false;
    *bytes = text.substr(index, size);
    index += size;
    return true;
  };
  try {
    std::string count_line;
    if (!read_line(&count_line))
      return {};
    int count = std::stoi(count_line);
    if (count < 0 || count > 32)
      return {};
    for (int n = 0; n < count; ++n) {
      std::string from_line;
      std::string to_line;
      std::string from;
      std::string to;
      if (!read_line(&from_line))
        return {};
      size_t from_size = static_cast<size_t>(std::stoul(from_line));
      if (!read_bytes(from_size, &from) || !read_line(&to_line))
        return {};
      size_t to_size = static_cast<size_t>(std::stoul(to_line));
      if (!read_bytes(to_size, &to))
        return {};
      if (!from.empty() && from.size() <= 256 && to.size() <= 256)
        out.push_back(BodyReplacement{std::move(from), std::move(to)});
    }
  } catch (...) {
    return {};
  }
  return out;
}

bool BinaryMime(const std::string& mime) {
  return mime.rfind("image/", 0) == 0 || mime.rfind("video/", 0) == 0 ||
         mime.rfind("audio/", 0) == 0 || mime.rfind("font/", 0) == 0 ||
         mime == "application/octet-stream" || mime == "application/wasm";
}

// Streaming literal replace. A needle that straddles two chunks stays in
// `pending` until the next chunk, or until `flush` at the end of the body.
// Needles are applied leftmost, longest first, and the replacement is not
// searched again.
void StreamReplace(const std::string& chunk,
                   bool flush,
                   const std::vector<BodyReplacement>& replacements,
                   std::string* pending,
                   std::string* produced) {
  std::string work = *pending;
  work.append(chunk);
  size_t max_len = 1;
  for (const auto& replacement : replacements)
    max_len = std::max(max_len, replacement.from.size());
  size_t limit = work.size();
  if (!flush)
    limit = work.size() > max_len - 1 ? work.size() - (max_len - 1) : 0;
  size_t cursor = 0;
  size_t index = 0;
  std::string out;
  while (index < limit) {
    const BodyReplacement* hit = nullptr;
    for (const auto& replacement : replacements) {
      if (replacement.from.empty() || index + replacement.from.size() > work.size())
        continue;
      if (work.compare(index, replacement.from.size(), replacement.from) == 0 &&
          (!hit || replacement.from.size() > hit->from.size()))
        hit = &replacement;
    }
    if (hit) {
      out.append(work, cursor, index - cursor);
      out.append(hit->to);
      index += hit->from.size();
      cursor = index;
    } else {
      ++index;
    }
  }
  size_t emitted = cursor > limit ? cursor : limit;
  if (cursor < emitted)
    out.append(work, cursor, emitted - cursor);
  *pending = work.substr(emitted);
  produced->append(out);
}

// Rewrites a response the way Firefox's filterResponseData does for `$replace`.
// The player then parses JSON that has no ad-placement keys.
class BodyReplaceFilter : public CefResponseFilter {
 public:
  explicit BodyReplaceFilter(std::vector<BodyReplacement> replacements)
      : replacements_(std::move(replacements)) {}

  bool InitFilter() override { return !replacements_.empty(); }

  FilterStatus Filter(void* data_in,
                      size_t data_in_size,
                      size_t& data_in_read,
                      void* data_out,
                      size_t data_out_size,
                      size_t& data_out_written) override {
    if (!data_out || data_out_size == 0)
      return RESPONSE_FILTER_ERROR;
    // A full output buffer makes the wrapper call again with an empty input.
    // That call is not the end of the body. The end is an empty call that was
    // not asked for that way, which is when the pending tail has to be emitted.
    bool continuation = continuation_;
    continuation_ = false;
    bool end = data_in_size == 0 && !continuation;
    data_in_read = data_in_size;
    if (data_in_size > 0 && data_in) {
      StreamReplace(std::string(static_cast<char*>(data_in), data_in_size), false,
                    replacements_, &pending_, &overflow_);
    } else if (end) {
      StreamReplace("", true, replacements_, &pending_, &overflow_);
    }
    size_t written = std::min(overflow_.size(), data_out_size);
    if (written > 0) {
      std::memcpy(data_out, overflow_.data(), written);
      overflow_.erase(0, written);
    }
    data_out_written = written;
    bool full = written == data_out_size;
    if (!overflow_.empty() && full) {
      continuation_ = true;
      return RESPONSE_FILTER_NEED_MORE_DATA;
    }
    if (!end && !pending_.empty())
      return RESPONSE_FILTER_NEED_MORE_DATA;
    if (!overflow_.empty())
      return RESPONSE_FILTER_NEED_MORE_DATA;
    return RESPONSE_FILTER_DONE;
  }

 private:
  std::vector<BodyReplacement> replacements_;
  std::string pending_;
  std::string overflow_;
  bool continuation_ = false;

  IMPLEMENT_REFCOUNTING(BodyReplaceFilter);
};

// Runs the adblock script before any page script. OnLoadStart's
// ExecuteJavaScript is queued and can lose that race.
class ScriptPrefixFilter : public CefResponseFilter {
 public:
  explicit ScriptPrefixFilter(std::string script) : script_(std::move(script)) {
    prefix_ = "<script>";
    for (size_t index = 0; index < script_.size(); ++index) {
      if (script_[index] == '<' && index + 1 < script_.size() && script_[index + 1] == '/') {
        prefix_ += "<\\/";
        ++index;
      } else {
        prefix_.push_back(script_[index]);
      }
    }
    prefix_ += "</script>";
  }

  bool InitFilter() override { return !prefix_.empty(); }

  FilterStatus Filter(void* data_in,
                      size_t data_in_size,
                      size_t& data_in_read,
                      void* data_out,
                      size_t data_out_size,
                      size_t& data_out_written) override {
    if (!data_out || data_out_size == 0)
      return RESPONSE_FILTER_ERROR;
    data_in_read = 0;
    data_out_written = 0;
    if (!sent_) {
      size_t take = std::min(prefix_.size() - prefix_sent_, data_out_size);
      if (take > 0) {
        std::memcpy(data_out, prefix_.data() + prefix_sent_, take);
        prefix_sent_ += take;
        data_out_written += take;
      }
      if (prefix_sent_ < prefix_.size())
        return RESPONSE_FILTER_NEED_MORE_DATA;
      sent_ = true;
    }
    size_t room = data_out_size - data_out_written;
    size_t copy = std::min(data_in_size, room);
    if (copy > 0 && data_in) {
      std::memcpy(static_cast<char*>(data_out) + data_out_written, data_in, copy);
      data_in_read = copy;
      data_out_written += copy;
    }
    if (data_in_read < data_in_size)
      return RESPONSE_FILTER_NEED_MORE_DATA;
    return RESPONSE_FILTER_DONE;
  }

 private:
  std::string script_;
  std::string prefix_;
  size_t prefix_sent_ = 0;
  bool sent_ = false;

  IMPLEMENT_REFCOUNTING(ScriptPrefixFilter);
};

// Returns true when the request should be cancelled. CSS is filled for every
// call that reaches Lisp, including an empty sheet, so a later navigation can
// replace an older one for the same host.
bool ConsultBlocker(const std::string& url,
                    const std::string& document_url,
                    const char* type,
                    std::string* css) {
  if (!g_request_cb.load() || !type || !HttpUrl(url))
    return false;
  auto job = std::make_shared<RequestJob>();
  job->url = url;
  job->document_url = document_url;
  job->type = type;
  {
    std::lock_guard<std::mutex> lock(g_request_mu);
    if (g_request_stop.load())
      return false;
    g_request_queue.push(job);
  }
  g_request_cv.notify_one();
  if (job->done.get_future().wait_for(std::chrono::seconds(2)) != std::future_status::ready)
    return false;
  if (css)
    *css = job->decision.css;
  return job->decision.block != 0;
}

void TrackBrowser(const CefRefPtr<CefBrowser>& browser) {
  if (!browser)
    return;
  std::lock_guard<std::mutex> lock(g_browser_mu);
  for (const auto& existing : g_browsers) {
    if (existing && existing->IsSame(browser))
      return;
  }
  g_browsers.push_back(browser);
}

void UntrackBrowser(const CefRefPtr<CefBrowser>& browser) {
  std::lock_guard<std::mutex> lock(g_browser_mu);
  g_browsers.erase(std::remove_if(g_browsers.begin(), g_browsers.end(),
                                  [&](const CefRefPtr<CefBrowser>& existing) {
                                    return !existing || (browser && existing->IsSame(browser));
                                  }),
                   g_browsers.end());
}

bool BrowsersOpen() {
  std::lock_guard<std::mutex> lock(g_browser_mu);
  return !g_browsers.empty();
}

// Views that have not reported a browser yet must keep the loop alive, or the
// browser is created after CefShutdown and its process is orphaned.
bool ViewsAwaitingBrowser() {
  std::lock_guard<std::mutex> lock(g_mu);
  for (const auto& entry : g_views) {
    const auto& view = entry.second;
    if (view && !view->close_started)
      return true;
  }
  return false;
}

void MaybeFinishShutdown() {
  if (!g_quitting.load() || g_closing_browsers || g_loop_done.load())
    return;
  if (BrowsersOpen() || ViewsAwaitingBrowser())
    return;
  // DropView is posted from OnBrowserDestroyed. Quitting on the next turn lets
  // that release finish before CefShutdown.
  CefPostTask(TID_UI, new ClosureTask([] {
                if (g_loop_done.load() || !g_quitting.load())
                  return;
                if (BrowsersOpen() || ViewsAwaitingBrowser())
                  return;
                g_panel_context = nullptr;
                CefQuitMessageLoop();
              }));
}

// Icon bytes and WM_CLASS supplied by the host before the first window. A
// Chrome-style window otherwise publishes Chromium's product logo and class.
struct AppIconPng {
  float scale = 1.f;
  std::vector<unsigned char> bytes;
};

std::mutex g_icon_mu;
std::vector<AppIconPng> g_icon_pngs;
int g_icon_generation = 0;
std::string g_window_class;

void RememberAppIcon(float scale, const void* png, size_t size) {
  if (!png || size == 0 || !(scale > 0.f))
    return;
  AppIconPng icon;
  icon.scale = scale;
  const auto* data = static_cast<const unsigned char*>(png);
  icon.bytes.assign(data, data + size);
  std::lock_guard<std::mutex> lock(g_icon_mu);
  g_icon_pngs.push_back(std::move(icon));
  ++g_icon_generation;
}

void RememberWindowClass(const char* name) {
  std::lock_guard<std::mutex> lock(g_icon_mu);
  g_window_class = name ? name : "";
}

#if defined(__linux__)
// Chrome-style windows register with the desktop as Chromium. When the host
// set a class, apply it so the desktop entry matches. The native window also
// has to be unmapped as soon as quit starts. CefWindow::Close finishes later,
// on the message loop, which a REPL does not exit.
void ForEachAncestor(CefWindowHandle handle, void (*visit)(Display*, Window)) {
  if (!handle || !visit)
    return;
  Display* display = XOpenDisplay(nullptr);
  if (!display)
    return;
  Window window = handle;
  for (int hop = 0; hop < 8; ++hop) {
    visit(display, window);
    Window root = 0;
    Window parent = 0;
    Window* children = nullptr;
    unsigned count = 0;
    if (!XQueryTree(display, window, &root, &parent, &children, &count))
      break;
    if (children)
      XFree(children);
    if (!parent || parent == root)
      break;
    window = parent;
  }
  XSync(display, False);
  XCloseDisplay(display);
}

struct BuiltIcon {
  CefRefPtr<CefImage> image;
  std::vector<unsigned long> property;
  int generation = -1;
};

bool& AppIconReleased() {
  static bool released = false;
  return released;
}

BuiltIcon& BuiltAppIcon() {
  static BuiltIcon built;
  // Drop the image before CefShutdown. Recreating it afterwards uses a
  // library that has already been torn down.
  if (AppIconReleased()) {
    built.image = nullptr;
    built.property.clear();
    return built;
  }
  int generation = 0;
  std::vector<AppIconPng> pngs;
  {
    std::lock_guard<std::mutex> lock(g_icon_mu);
    generation = g_icon_generation;
    pngs = g_icon_pngs;
  }
  if (built.generation == generation && (built.image || pngs.empty()))
    return built;
  if (pngs.empty()) {
    built.image = nullptr;
    built.property.clear();
    built.generation = generation;
    return built;
  }
  // Decode each file alone. One CefImage keeps a single representation, and
  // the desktop then scales that image to the taskbar size.
  struct DecodedIcon {
    int width = 0;
    int height = 0;
    float scale = 1.f;
    std::vector<unsigned char> png;
    std::vector<unsigned char> pixels;
  };
  std::vector<DecodedIcon> decoded;
  for (const auto& png : pngs) {
    if (png.bytes.size() < 8)
      continue;
    CefRefPtr<CefImage> one = CefImage::CreateImage();
    if (!one->AddPNG(1.f, png.bytes.data(), png.bytes.size()))
      continue;
    int width = 0;
    int height = 0;
    CefRefPtr<CefBinaryValue> bitmap = one->GetAsBitmap(
        1.f, CEF_COLOR_TYPE_RGBA_8888, CEF_ALPHA_TYPE_POSTMULTIPLIED, width, height);
    if (!bitmap || width <= 0 || height <= 0)
      continue;
    size_t nbytes = bitmap->GetSize();
    size_t count = static_cast<size_t>(width) * static_cast<size_t>(height);
    if (nbytes < count * 4)
      continue;
    DecodedIcon icon;
    icon.width = width;
    icon.height = height;
    icon.png = png.bytes;
    icon.pixels.resize(nbytes);
    bitmap->GetData(icon.pixels.data(), nbytes, 0);
    decoded.push_back(std::move(icon));
  }
  std::sort(decoded.begin(), decoded.end(), [](const DecodedIcon& a, const DecodedIcon& b) {
    return a.width > b.width;
  });
  decoded.erase(std::unique(decoded.begin(), decoded.end(),
                            [](const DecodedIcon& a, const DecodedIcon& b) {
                              return a.width == b.width && a.height == b.height;
                            }),
                decoded.end());
  int base = decoded.empty() ? 16 : decoded.back().width;
  if (base <= 0)
    base = 16;
  CefRefPtr<CefImage> image = CefImage::CreateImage();
  for (auto it = decoded.rbegin(); it != decoded.rend(); ++it) {
    it->scale = static_cast<float>(it->width) / static_cast<float>(base);
    image->AddPNG(it->scale, it->png.data(), it->png.size());
  }
  std::vector<unsigned long> property;
  // Largest first. Some window managers use the first icon in the property.
  for (const DecodedIcon& icon : decoded) {
    size_t count = static_cast<size_t>(icon.width) * static_cast<size_t>(icon.height);
    property.push_back(static_cast<unsigned long>(icon.width));
    property.push_back(static_cast<unsigned long>(icon.height));
    for (size_t i = 0; i < count; ++i) {
      size_t offset = i * 4;
      unsigned long argb = (static_cast<unsigned long>(icon.pixels[offset + 3]) << 24) |
                           (static_cast<unsigned long>(icon.pixels[offset]) << 16) |
                           (static_cast<unsigned long>(icon.pixels[offset + 1]) << 8) |
                           static_cast<unsigned long>(icon.pixels[offset + 2]);
      property.push_back(argb);
    }
  }
  built.image = image->IsEmpty() ? nullptr : image;
  built.property = std::move(property);
  built.generation = generation;
  return built;
}

std::string g_naming_instance;

void SetHostClass(Display* display, Window window) {
  std::string name;
  {
    std::lock_guard<std::mutex> lock(g_icon_mu);
    name = g_window_class;
  }
  if (name.empty())
    return;
  // Both fields are the desktop id. StartupWMClass is matched as given.
  XClassHint hint;
  hint.res_name = const_cast<char*>(
      g_naming_instance.empty() ? name.c_str() : g_naming_instance.c_str());
  hint.res_class = const_cast<char*>(name.c_str());
  XSetClassHint(display, window, &hint);
}

void SetHostIcon(Display* display, Window window) {
  const std::vector<unsigned long>& property = BuiltAppIcon().property;
  if (property.empty())
    return;
  Atom atom = XInternAtom(display, "_NET_WM_ICON", False);
  XChangeProperty(display, window, atom, XA_CARDINAL, 32, PropModeReplace,
                  reinterpret_cast<unsigned char*>(const_cast<unsigned long*>(property.data())),
                  static_cast<int>(property.size()));
}

void SetHostIdentity(Display* display, Window window) {
  SetHostClass(display, window);
  SetHostIcon(display, window);
}

void UnmapNative(Display* display, Window window) { XUnmapWindow(display, window); }

void NameNativeWindow(CefRefPtr<CefWindow> window, const std::string& instance) {
  if (!window)
    return;
  g_naming_instance = instance;
  ForEachAncestor(window->GetWindowHandle(), SetHostIdentity);
  g_naming_instance.clear();
}

void UnmapNativeWindow(CefRefPtr<CefWindow> window) {
  if (window)
    ForEachAncestor(window->GetWindowHandle(), UnmapNative);
}

void ApplyHostIdentity(CefRefPtr<CefWindow> window, const std::string& instance) {
  if (!window)
    return;
  BuiltIcon& icon = BuiltAppIcon();
  if (icon.image) {
    window->SetWindowIcon(icon.image);
    window->SetWindowAppIcon(icon.image);
  }
  NameNativeWindow(window, instance);
}

void ReleaseAppIcon() {
  AppIconReleased() = true;
  BuiltIcon& icon = BuiltAppIcon();
  icon.image = nullptr;
  icon.property.clear();
}
#else
void UnmapNativeWindow(CefRefPtr<CefWindow> window) { (void)window; }
void ApplyHostIdentity(CefRefPtr<CefWindow> window, const std::string& instance) {
  (void)window;
  (void)instance;
}
void ReleaseAppIcon() {}
#endif

void CloseTrackedBrowsers() {
  g_closing_browsers = true;
  std::vector<CefRefPtr<CefBrowser>> browsers;
  {
    std::lock_guard<std::mutex> lock(g_browser_mu);
    browsers = g_browsers;
  }
  std::vector<std::shared_ptr<ViewRecord>> views;
  {
    std::lock_guard<std::mutex> lock(g_mu);
    for (const auto& entry : g_views)
      views.push_back(entry.second);
  }
  for (const auto& view : views) {
    if (!view)
      continue;
    view->destroying = true;
    view->pending.clear();
    CefRefPtr<CefBrowser> browser = view->browser;
    if (!browser && view->widget)
      browser = view->widget->GetBrowser();
    if (!browser)
      continue;
    view->browser = browser;
    view->close_started = true;
    browsers.push_back(browser);
  }
  {
    std::lock_guard<std::mutex> lock(g_mu);
    for (const auto& entry : g_windows)
      if (entry.second)
        UnmapNativeWindow(entry.second->window);
  }
  for (const auto& browser : browsers) {
    if (!browser || !browser->GetHost())
      continue;
    browser->GetHost()->SetAudioMuted(true);
    browser->GetHost()->CloseBrowser(true);
  }
  g_closing_browsers = false;
  {
    std::lock_guard<std::mutex> lock(g_mu);
    for (const auto& entry : g_views) {
      if (entry.second)
        entry.second->close_started = true;
    }
  }
  // Release the CEF objects on the next turn, while the loop can still run
  // their destructors. Releasing them after the loop returns deadlocks, and
  // leaving them for CefShutdown destroys an observer list that is not empty.
  CefPostTask(TID_UI, new ClosureTask([] {
                if (g_loop_done.load())
                  return;
                g_menu = nullptr;
                g_download_callbacks.clear();
                ReleaseAppIcon();
                {
                  std::lock_guard<std::mutex> lock(g_browser_mu);
                  g_browsers.clear();
                }
                {
                  std::lock_guard<std::mutex> lock(g_mu);
                  for (auto& entry : g_views) {
                    if (!entry.second)
                      continue;
                    entry.second->pending.clear();
                    entry.second->browser = nullptr;
                    entry.second->widget = nullptr;
                    entry.second->context = nullptr;
                    entry.second->devtools_observer = nullptr;
                    entry.second->devtools_registration = nullptr;
                  }
                  g_views.clear();
                  for (auto& entry : g_windows) {
                    if (!entry.second)
                      continue;
                    entry.second->window = nullptr;
                    entry.second->delegate = nullptr;
                    entry.second->layout = nullptr;
                  }
                  g_windows.clear();
                }
                CefQuitMessageLoop();
              }));
}

void BeginShutdown() {
  if (!g_initialized.load())
    return;
  bool already = false;
  if (!g_quitting.compare_exchange_strong(already, true))
    return;
  std::fprintf(stderr, "cl-cef prepare shutdown\n");
  std::fflush(stderr);
  // CloseBrowser can stall. Quit anyway so the process is not stuck.
  std::thread([] {
    std::this_thread::sleep_for(std::chrono::seconds(2));
    if (!g_quitting.load() || g_loop_done.load() || !g_initialized.load())
      return;
    PostUI([] {
      if (!g_loop_done.load())
        CefQuitMessageLoop();
    });
  }).detach();
  PostUI([] { CloseTrackedBrowsers(); });
}

bool SwitchListHas(const char* name, const std::string& item) {
  std::string list =
      "," +
      CefCommandLine::GetGlobalCommandLine()->GetSwitchValue(name).ToString() +
      ",";
  return !item.empty() && list.find("," + item + ",") != std::string::npos;
}

std::string OriginWithoutSlash(const CefString& origin) {
  std::string text = origin.ToString();
  if (!text.empty() && text.back() == '/')
    text.pop_back();
  return text;
}

void UpdatePopupWindowTitle(const std::shared_ptr<ViewRecord>& popup) {
  if (!popup->browser || popup->destroying)
    return;
  auto view = CefBrowserView::GetForBrowser(popup->browser);
  if (auto window = view ? view->GetWindow() : nullptr)
    window->SetTitle(popup->title.empty() || popup->title == "about:blank" ? "Popup" : popup->title);
}

class Client : public CefClient,
               public CefFrameHandler,
               public CefLifeSpanHandler,
               public CefLoadHandler,
               public CefDisplayHandler,
               public CefKeyboardHandler,
               public CefCommandHandler,
               public CefRequestHandler,
               public CefResourceRequestHandler,
               public CefDownloadHandler,
               public CefContextMenuHandler,
               public CefFocusHandler,
               public CefPermissionHandler {
 public:
  explicit Client(int view_id, std::shared_ptr<ViewRecord> popup = nullptr)
      : view_id_(view_id),
        popup_(std::move(popup)),
        router_(CefMessageRouterBrowserSide::Create(CefMessageRouterConfig())),
        queries_(new QueryHandler(view_id)) {
    if (router_)
      router_->AddHandler(queries_.get(), false);
  }

  CefRefPtr<CefLifeSpanHandler> GetLifeSpanHandler() override { return this; }
  CefRefPtr<CefFrameHandler> GetFrameHandler() override { return this; }
  CefRefPtr<CefLoadHandler> GetLoadHandler() override { return this; }
  CefRefPtr<CefDisplayHandler> GetDisplayHandler() override { return this; }
  CefRefPtr<CefKeyboardHandler> GetKeyboardHandler() override { return this; }
  CefRefPtr<CefCommandHandler> GetCommandHandler() override { return this; }
  CefRefPtr<CefRequestHandler> GetRequestHandler() override { return this; }
  CefRefPtr<CefPermissionHandler> GetPermissionHandler() override {
    return this;
  }
  CefRefPtr<CefDownloadHandler> GetDownloadHandler() override { return this; }

  bool OnShowPermissionPrompt(
      CefRefPtr<CefBrowser> browser,
      uint64_t prompt_id,
      const CefString& requesting_origin,
      uint32_t requested_permissions,
      CefRefPtr<CefPermissionPromptCallback> callback) override {
    (void)browser;
    (void)prompt_id;
    const uint32_t capture = CEF_PERMISSION_TYPE_MIC_STREAM | CEF_PERMISSION_TYPE_CAMERA_STREAM;
    const char* list = nullptr;
    if (requested_permissions == CEF_PERMISSION_TYPE_NOTIFICATIONS)
      list = "cl-cef-notification-origins";
    else if (requested_permissions && !(requested_permissions & ~capture))
      list = "cl-cef-media-origins";
    if (!list)
      return false;
    callback->Continue(SwitchListHas(list, OriginWithoutSlash(requesting_origin))
                           ? CEF_PERMISSION_RESULT_ACCEPT
                           : CEF_PERMISSION_RESULT_DENY);
    return true;
  }

  bool OnRequestMediaAccessPermission(
      CefRefPtr<CefBrowser> browser,
      CefRefPtr<CefFrame> frame,
      const CefString& requesting_origin,
      uint32_t requested_permissions,
      CefRefPtr<CefMediaAccessCallback> callback) override {
    (void)browser;
    (void)frame;
    if (SwitchListHas("cl-cef-media-origins", OriginWithoutSlash(requesting_origin)))
      callback->Continue(requested_permissions & (CEF_MEDIA_PERMISSION_DEVICE_AUDIO_CAPTURE |
                                                  CEF_MEDIA_PERMISSION_DEVICE_VIDEO_CAPTURE));
    else
      callback->Cancel();
    return true;
  }
  CefRefPtr<CefContextMenuHandler> GetContextMenuHandler() override { return this; }
  CefRefPtr<CefFocusHandler> GetFocusHandler() override { return this; }

  bool OnProcessMessageReceived(CefRefPtr<CefBrowser> browser,
                                CefRefPtr<CefFrame> frame,
                                CefProcessId source_process,
                                CefRefPtr<CefProcessMessage> message) override {
    if (source_process == PID_RENDERER && message->GetName() == "cl-cef-unhandled-arrow") {
      auto view = FindView(view_id_);
      if (BrowserBelongsToView(view, browser) && frame->IsFocused())
        cl_cef_view_send_vertical_arrow(view_id_, message->GetArgumentList()->GetBool(0));
      return true;
    }
    return router_ && router_->OnProcessMessageReceived(browser, frame, source_process, message);
  }

  void OnBeforeDevToolsPopup(CefRefPtr<CefBrowser> browser,
                             CefWindowInfo& window_info,
                             CefRefPtr<CefClient>& client,
                             CefBrowserSettings& settings,
                             CefRefPtr<CefDictionaryValue>& extra_info,
                             bool* use_default_window) override {
    (void)browser;
    (void)window_info;
    (void)settings;
    (void)extra_info;
    client = nullptr;
    if (use_default_window)
      *use_default_window = true;
  }

  void OnAfterCreated(CefRefPtr<CefBrowser> browser) override {
    if (!browser)
      return;
    TrackBrowser(browser);
    if (popup_) {
      std::lock_guard<std::mutex> lock(g_mu);
      g_views[view_id_] = popup_;
    }
    auto view = FindView(view_id_);
    if (!BrowserBelongsToView(view, browser))
      return;
    // The view was dropped while creation was in flight. Close the browser
    // without the window: DoClose treats a missing view as already detached.
    // A shutdown that starts before this callback has to close the browser too,
    // or the render process outlives Nyxt.
    if (!view || g_quitting.load()) {
      if (view) {
        view->browser = browser;
        view->destroying = true;
        view->close_started = true;
        g_browser_to_view[browser->GetIdentifier()] = view_id_;
      }
      browser->GetHost()->SetAudioMuted(true);
      browser->GetHost()->CloseBrowser(true);
      return;
    }
    view->browser = browser;
    g_browser_to_view[browser->GetIdentifier()] = view_id_;
    // Level 0 is 100%. SetZoomLevel(0) asks for the context default, which is
    // 100% in a context that has no stored about:blank zoom.
    if (view->isolated)
      browser->GetHost()->SetZoomLevel(0.0);
#ifdef CL_CEF_HAS_CORNER_RADIUS
    if (view->widget && view->corner_radius > 0)
      view->widget->SetCornerRadius(view->corner_radius);
#endif
    // Delete can win the race against creation. Release the view once this
    // callback has returned. CloseBrowser does not finish while the window
    // refuses CanClose, so the renderer process would keep running.
    if (view->destroying) {
      view->pending.clear();
      if (!view->close_started) {
        auto held = view;
        CefPostTask(TID_UI, new ClosureTask([held]() {
                      held->close_started = true;
                      held->browser = nullptr;
                      held->widget = nullptr;
                      DropView(held);
                    }));
      }
      return;
    }
    auto pending = std::move(view->pending);
    view->pending.clear();
    // These run while the view is being attached. Calling them inline re-enters
    // AddChildView (a queued LoadURL is the usual case) and the message loop
    // never returns.
    for (const auto& fn : pending)
      CefPostTask(TID_UI, new ClosureTask([fn, browser]() { fn(browser); }));
    if (popup_)
      CefPostTask(TID_UI, new ClosureTask([popup = popup_]() { UpdatePopupWindowTitle(popup); }));
  }

  bool OnBeforePopup(CefRefPtr<CefBrowser> browser,
                     CefRefPtr<CefFrame> frame,
                     int popup_id,
                     const CefString& target_url,
                     const CefString& target_frame_name,
                     CefLifeSpanHandler::WindowOpenDisposition target_disposition,
                     bool user_gesture,
                     const CefPopupFeatures& popup_features,
                     CefWindowInfo& window_info,
                     CefRefPtr<CefClient>& client,
                     CefBrowserSettings& settings,
                     CefRefPtr<CefDictionaryValue>& extra_info,
                     bool* no_javascript_access) override {
    (void)popup_id;
    (void)frame;
    (void)user_gesture;
    (void)popup_features;
    (void)window_info;
    (void)settings;
    (void)extra_info;
    (void)no_javascript_access;
    const bool separate_window = target_disposition == CEF_WOD_NEW_POPUP ||
                                 target_disposition == CEF_WOD_NEW_WINDOW;
    if (Emit(view_id_, "{\"event\":\"window-open\",\"url\":" + JsonString(target_url.ToString()) +
                       ",\"frameName\":" + JsonString(target_frame_name.ToString()) +
                       ",\"newWindow\":" + (separate_window ? "true}" : "false}")))
      return true;

    auto child = std::make_shared<ViewRecord>();
    child->id = AllocateId();
    child->opener_instance = WindowInstance(browser);
    if (auto opener = FindView(view_id_)) {
      child->images.store(opener->images.load());
      child->blocked_hosts.store(opener->blocked_hosts.load());
    }
    client = new Client(child->id, child);
    return false;
  }

  // Returning false asks CEF to close the top-level window. That removes the
  // page from the UI and leaves the browser, and its audio, running.
  // During process shutdown the window is going away too, and returning true
  // cancels the browser close, so the Chromium processes stay up.
  bool DoClose(CefRefPtr<CefBrowser> browser) override {
    if (g_quitting.load())
      return false;
    auto view = FindView(view_id_);
    if (!BrowserBelongsToView(view, browser))
      return false;
    return !view || view->destroying;
  }

  void OnBeforeClose(CefRefPtr<CefBrowser> browser) override {
    auto view = FindView(view_id_);
    if (!BrowserBelongsToView(view, browser)) {
      if (browser) {
        g_browser_to_view.erase(browser->GetIdentifier());
        UntrackBrowser(browser);
      }
      return;
    }
    if (router_) {
      router_->RemoveHandler(queries_.get());
      router_->OnBeforeClose(browser);
    }
    if (view) {
      view->browser = nullptr;
      view->close_started = true;
    }
    if (browser) {
      g_browser_to_view.erase(browser->GetIdentifier());
      UntrackBrowser(browser);
    }
    Emit(view_id_, "{\"event\":\"closed\"}");
    if (popup_)
      DropView(popup_);
    MaybeFinishShutdown();
  }

  void OnLoadingStateChange(CefRefPtr<CefBrowser> browser,
                            bool is_loading,
                            bool can_go_back,
                            bool can_go_forward) override {
    (void)browser;
    (void)can_go_back;
    (void)can_go_forward;
    (void)is_loading;
  }

  void OnFrameDestroyed(CefRefPtr<CefBrowser>, CefRefPtr<CefFrame> frame) override {
    queries_->ForgetFocus(frame);
  }

  void OnLoadStart(CefRefPtr<CefBrowser> browser,
                   CefRefPtr<CefFrame> frame,
                   TransitionType transition_type) override {
    (void)browser;
    (void)transition_type;
    if (!frame)
      return;
    auto view = FindView(view_id_);
    if (!view || view->destroying)
      return;
    ApplyScripts(view, frame, true);
    queries_->ForgetFocus(frame);
    std::string cosmetic = CosmeticFor(frame->GetURL().ToString());
    if (!cosmetic.empty())
      ApplyCss(frame, "cl-cef-adblock", cosmetic);
    if (!frame->IsMain())
      return;
    Emit(view_id_,
         "{\"event\":\"did-start-loading\",\"url\":" + JsonString(frame->GetURL().ToString()) + "}");
  }

  void OnLoadEnd(CefRefPtr<CefBrowser> browser,
                 CefRefPtr<CefFrame> frame,
                 int http_status_code) override {
    (void)browser;
    (void)http_status_code;
    if (!frame)
      return;
    auto view = FindView(view_id_);
    if (!view || view->destroying)
      return;
    ApplyScripts(view, frame, false);
    std::string cosmetic = CosmeticFor(frame->GetURL().ToString());
    if (!cosmetic.empty())
      ApplyCss(frame, "cl-cef-adblock", cosmetic);
    if (!frame->IsMain())
      return;
    Emit(view_id_,
         "{\"event\":\"did-finish-load\",\"url\":" + JsonString(frame->GetURL().ToString()) + "}");
  }

  void OnLoadError(CefRefPtr<CefBrowser> browser,
                   CefRefPtr<CefFrame> frame,
                   ErrorCode error_code,
                   const CefString& error_text,
                   const CefString& failed_url) override {
    (void)browser;
    if (!frame || !frame->IsMain())
      return;
    auto view = FindView(view_id_);
    if (!view || view->destroying)
      return;
    Emit(view_id_,
         "{\"event\":\"did-fail-load\",\"url\":" + JsonString(failed_url.ToString()) +
             ",\"errorCode\":" + std::to_string(static_cast<int>(error_code)) +
             ",\"errorText\":" + JsonString(error_text.ToString()) + "}");
  }

  void OnAddressChange(CefRefPtr<CefBrowser> browser,
                       CefRefPtr<CefFrame> frame,
                       const CefString& url) override {
    (void)browser;
    if (!frame || !frame->IsMain())
      return;
    auto view = FindView(view_id_);
    if (!view || view->destroying)
      return;
    Emit(view_id_, "{\"event\":\"address-change\",\"url\":" + JsonString(url.ToString()) + "}");
  }

  void OnTitleChange(CefRefPtr<CefBrowser> browser, const CefString& title) override {
    (void)browser;
    auto view = FindView(view_id_);
    if (!view || view->destroying)
      return;
    view->title = title.ToString();
    if (popup_)
      UpdatePopupWindowTitle(popup_);
    Emit(view_id_, "{\"event\":\"page-title-updated\",\"title\":" + JsonString(title.ToString()) + "}");
  }

  void OnFullscreenModeChange(CefRefPtr<CefBrowser> browser, bool fullscreen) override {
    (void)browser;
    Emit(view_id_,
         std::string("{\"event\":\"fullscreen\",\"fullscreen\":") +
             (fullscreen ? "true}" : "false}"));
  }

  // Ctrl+K and Ctrl+L focus a toolbar this Chrome window does not have.
  // The default command destroys a panel whose delegate is already gone, and
  // CefViewView's destructor then CHECKs on the UI thread.
  bool OnChromeCommand(CefRefPtr<CefBrowser> browser,
                       int command_id,
                       cef_window_open_disposition_t disposition) override {
    (void)browser;
    (void)disposition;
    switch (command_id) {
      case IDC_FOCUS_TOOLBAR:
      case IDC_FOCUS_LOCATION:
      case IDC_FOCUS_SEARCH:
      case IDC_FOCUS_MENU_BAR:
      case IDC_FOCUS_BOOKMARKS:
      case IDC_FOCUS_INACTIVE_POPUP_FOR_ACCESSIBILITY:
        return true;
      default:
        return false;
    }
  }

  bool OnPreKeyEvent(CefRefPtr<CefBrowser> browser,
                     const CefKeyEvent& event,
                     CefEventHandle os_event,
                     bool* is_keyboard_shortcut) override {
    (void)os_event;
    (void)is_keyboard_shortcut;
    if (event.type != KEYEVENT_RAWKEYDOWN && event.type != KEYEVENT_KEYUP)
      return false;
    const char* type = event.type == KEYEVENT_KEYUP ? "keyUp" : "keyDown";
    std::string character;
    if (event.character >= 32 && event.character < 127)
      character.assign(1, static_cast<char>(event.character));
    const auto focus = queries_->FocusedTarget(browser);
    int consumed = Emit(
        view_id_,
        std::string("{\"event\":\"before-input-event\",\"type\":") + JsonString(type) +
            ",\"windowsKeyCode\":" + std::to_string(event.windows_key_code) +
            ",\"focusOnEditableField\":" + (event.focus_on_editable_field ? "true" : "false") +
            ",\"focusOnRichEditor\":" + (focus == QueryHandler::Focus::RichEditor ? "true" : "false") +
            ",\"focusOnControl\":" + (focus != QueryHandler::Focus::Document ? "true" : "false") +
            ",\"modifiers\":" + std::to_string(event.modifiers) +
            ",\"character\":" + JsonString(character) +
            ",\"shift\":" + ((event.modifiers & EVENTFLAG_SHIFT_DOWN) ? "true" : "false") +
            ",\"control\":" + ((event.modifiers & EVENTFLAG_CONTROL_DOWN) ? "true" : "false") +
            ",\"alt\":" + ((event.modifiers & EVENTFLAG_ALT_DOWN) ? "true" : "false") +
            ",\"meta\":" + ((event.modifiers & EVENTFLAG_COMMAND_DOWN) ? "true" : "false") + "}");
    return consumed != 0;
  }

  // Called after the page has seen the key. Chrome then runs browser
  // accelerators. Ctrl+K focuses a toolbar this window does not have, and
  // that destroys a panel whose delegate is already gone.
  bool OnKeyEvent(CefRefPtr<CefBrowser> browser,
                  const CefKeyEvent& event,
                  CefEventHandle os_event) override {
    (void)browser;
    (void)os_event;
    if (event.type != KEYEVENT_RAWKEYDOWN)
      return false;
    return (event.modifiers & (EVENTFLAG_CONTROL_DOWN | EVENTFLAG_ALT_DOWN |
                               EVENTFLAG_COMMAND_DOWN)) != 0;
  }

  // Middle-click and Control-click ask for a new tab. This window has no tab
  // strip. Report the gesture and cancel it. Returning false would navigate
  // the page that was clicked.
  bool OnOpenURLFromTab(CefRefPtr<CefBrowser> browser,
                        CefRefPtr<CefFrame> frame,
                        const CefString& target_url,
                        CefRequestHandler::WindowOpenDisposition target_disposition,
                        bool user_gesture) override {
    const char* disposition = nullptr;
    switch (target_disposition) {
      case CEF_WOD_NEW_WINDOW: {
        const auto url = target_url.ToString();
        if (!user_gesture || !browser->GetHost()->GetRequestContext()->IsSame(
                                 CefRequestContext::GetGlobalContext()))
          return false;
        const bool local_file = url.rfind("file://", 0) == 0 && frame && frame->IsMain() &&
                                frame->GetURL().ToString().rfind("file://", 0) == 0;
        if (!HttpUrl(url) && !local_file)
          return false;
        return Emit(-1, "{\"event\":\"open-link-window\",\"url\":" + JsonString(url) +
                        ",\"instance\":" + JsonString(WindowInstance(browser)) + "}") != 0;
      }
      case CEF_WOD_NEW_BACKGROUND_TAB:
        disposition = "background-tab";
        break;
      case CEF_WOD_NEW_FOREGROUND_TAB:
        disposition = "foreground-tab";
        break;
      default:
        return false;
    }
    int consumed = Emit(view_id_,
                        std::string("{\"event\":\"open-url-from-tab\",\"url\":") +
                            JsonString(target_url.ToString()) +
                            ",\"disposition\":" + JsonString(disposition) + "}");
    return consumed != 0;
  }

  bool OnBeforeBrowse(CefRefPtr<CefBrowser> browser,
                      CefRefPtr<CefFrame> frame,
                      CefRefPtr<CefRequest> request,
                      bool user_gesture,
                      bool is_redirect) override {
    (void)request;
    (void)user_gesture;
    if (router_)
      router_->OnBeforeBrowse(browser, frame);
    if (is_redirect && frame && frame->IsMain() && request)
      Emit(view_id_,
           "{\"event\":\"did-redirect-navigation\",\"url\":" +
               JsonString(request->GetURL().ToString()) + "}");
    return false;
  }

  CefRefPtr<CefResourceRequestHandler> GetResourceRequestHandler(
      CefRefPtr<CefBrowser> browser,
      CefRefPtr<CefFrame> frame,
      CefRefPtr<CefRequest> request,
      bool is_navigation,
      bool is_download,
      const CefString& request_initiator,
      bool& disable_default_handling) override {
    (void)browser;
    (void)frame;
    (void)request;
    (void)is_navigation;
    (void)is_download;
    (void)request_initiator;
    (void)disable_default_handling;
    return this;
  }

  void OnRenderProcessTerminated(CefRefPtr<CefBrowser> browser,
                                 TerminationStatus status,
                                 int error_code,
                                 const CefString& error_string) override {
    (void)browser;
    (void)status;
    (void)error_code;
    (void)error_string;
    auto record = FindView(view_id_);
    if (record && record->devtools_observer)
      record->devtools_observer->CancelAll();
  }

  void OnProtocolExecution(CefRefPtr<CefBrowser> browser,
                           CefRefPtr<CefFrame> frame,
                           CefRefPtr<CefRequest> request,
                           bool& allow_os_execution) override {
    (void)browser;
    (void)frame;
    if (!request)
      return;
    std::string url = request->GetURL().ToString();
    allow_os_execution = SwitchListHas("cl-cef-external-schemes",
                                       url.substr(0, url.find(':')));
  }

  CefResourceRequestHandler::ReturnValue OnBeforeResourceLoad(
      CefRefPtr<CefBrowser> browser,
      CefRefPtr<CefFrame> frame,
      CefRefPtr<CefRequest> request,
      CefRefPtr<CefCallback> callback) override {
    (void)browser;
    if (!request || !callback)
      return RV_CONTINUE;
    auto record = FindView(view_id_);
    if (record && !record->images.load()) {
      cef_resource_type_t kind = request->GetResourceType();
      if (kind == RT_IMAGE || kind == RT_FAVICON)
        return RV_CANCEL;
    }
    std::string url = request->GetURL().ToString();
    if (record) {
      auto hosts = record->blocked_hosts.load();
      if (hosts && HostBlocked(*hosts, url))
        return RV_CANCEL;
    }
    const char* type = ResourceTypeName(request->GetResourceType());
    if (!g_request_cb.load() || !type || !HttpUrl(url))
      return RV_CONTINUE;
    auto job = std::make_shared<RequestJob>();
    job->url = url;
    job->document_url = DocumentUrl(request, frame);
    job->type = type;
    job->id = request->GetIdentifier();
    job->async = callback;
    {
      std::lock_guard<std::mutex> lock(g_request_mu);
      if (g_request_stop.load())
        return RV_CONTINUE;
      g_request_queue.push(job);
    }
    g_request_cv.notify_one();
    ArmRequestTimeout(job);
    return RV_CONTINUE_ASYNC;
  }

  CefRefPtr<CefResponseFilter> GetResourceResponseFilter(
      CefRefPtr<CefBrowser> browser,
      CefRefPtr<CefFrame> frame,
      CefRefPtr<CefRequest> request,
      CefRefPtr<CefResponse> response) override {
    (void)browser;
    (void)frame;
    if (!request)
      return nullptr;
    auto replacements = ParseReplacements(ReplacementsText(request->GetIdentifier()));
    std::string mime = response ? response->GetMimeType().ToString() : std::string();
    for (char& character : mime)
      character = static_cast<char>(std::tolower(static_cast<unsigned char>(character)));
    if (!replacements.empty() && !BinaryMime(mime))
      return new BodyReplaceFilter(std::move(replacements));
    if (request->GetResourceType() == RT_MAIN_FRAME && !BinaryMime(mime)) {
      std::string cosmetic = CosmeticFor(request->GetURL().ToString());
      auto split = cosmetic.find('\x1e');
      if (split != std::string::npos && split + 1 < cosmetic.size())
        return new ScriptPrefixFilter(cosmetic.substr(split + 1));
    }
    return nullptr;
  }

  void OnResourceLoadComplete(CefRefPtr<CefBrowser> browser,
                              CefRefPtr<CefFrame> frame,
                              CefRefPtr<CefRequest> request,
                              CefRefPtr<CefResponse> response,
                              URLRequestStatus status,
                              int64_t received_content_length) override {
    (void)browser;
    (void)frame;
    (void)response;
    (void)status;
    (void)received_content_length;
    if (request)
      ForgetReplacements(request->GetIdentifier());
  }

  void OnResourceRedirect(CefRefPtr<CefBrowser> browser,
                          CefRefPtr<CefFrame> frame,
                          CefRefPtr<CefRequest> request,
                          CefRefPtr<CefResponse> response,
                          CefString& new_url) override {
    (void)browser;
    (void)response;
    if (!frame || !frame->IsMain() || !request ||
        request->GetResourceType() != RT_MAIN_FRAME)
      return;
    Emit(view_id_,
         "{\"event\":\"did-redirect-navigation\",\"url\":" + JsonString(new_url.ToString()) + "}");
  }

  bool CanDownload(CefRefPtr<CefBrowser> browser,
                   const CefString& url,
                   const CefString& request_method) override {
    (void)browser;
    (void)url;
    (void)request_method;
    return true;
  }

  bool OnBeforeDownload(CefRefPtr<CefBrowser> browser,
                        CefRefPtr<CefDownloadItem> download_item,
                        const CefString& suggested_name,
                        CefRefPtr<CefBeforeDownloadCallback> callback) override {
    (void)browser;
    if (callback && download_item) {
      std::string name = suggested_name.ToString();
      for (char& character : name) {
        if (character == '/' || character == '\\')
          character = '_';
      }
      if (name.empty())
        name = "download";
      std::string directory = g_download_directory.empty() ? "/tmp" : g_download_directory;
      callback->Continue(directory + "/" + name, false);
    }
    return true;
  }

  void OnDownloadUpdated(CefRefPtr<CefBrowser> browser,
                         CefRefPtr<CefDownloadItem> download_item,
                         CefRefPtr<CefDownloadItemCallback> callback) override {
    (void)browser;
    if (!download_item)
      return;
    uint32_t id = download_item->GetId();
    if (!download_item->IsInProgress())
      g_download_callbacks.erase(id);
    else if (callback)
      g_download_callbacks[id] = callback;
    const char* state = "interrupted";
    if (download_item->IsComplete())
      state = "completed";
    else if (download_item->IsCanceled())
      state = "cancelled";
    else if (download_item->IsInProgress())
      state = "progressing";
    int percent = download_item->GetPercentComplete();
    if (percent < 0)
      percent = download_item->IsComplete() ? 100 : 0;
    Emit(-1,
         std::string("{\"event\":\"download-item-updated\",\"id\":") + std::to_string(id) +
             ",\"url\":" + JsonString(download_item->GetURL().ToString()) +
             ",\"state\":" + JsonString(state) +
             ",\"receivedBytes\":" + std::to_string(download_item->GetReceivedBytes()) +
             ",\"totalBytes\":" + std::to_string(download_item->GetTotalBytes()) +
             ",\"percentComplete\":" + std::to_string(percent) +
             ",\"savePath\":" + JsonString(download_item->GetFullPath().ToString()) + "}");
  }

  void OnBeforeContextMenu(CefRefPtr<CefBrowser> browser,
                           CefRefPtr<CefFrame> frame,
                           CefRefPtr<CefContextMenuParams> params,
                           CefRefPtr<CefMenuModel> model) override {
    (void)browser;
    (void)frame;
    (void)params;
    if (!model)
      return;
    model->AddSeparator();
    g_menu = model;
    Emit(view_id_, "{\"event\":\"context-menu\"}");
    g_menu = nullptr;
  }

  bool OnContextMenuCommand(CefRefPtr<CefBrowser> browser,
                            CefRefPtr<CefFrame> frame,
                            CefRefPtr<CefContextMenuParams> params,
                            int command_id,
                            EventFlags event_flags) override {
    (void)browser;
    (void)frame;
    (void)params;
    (void)event_flags;
    if (command_id < MENU_ID_USER_FIRST)
      return false;
    Emit(view_id_,
         "{\"event\":\"context-menu-command\",\"commandId\":" + std::to_string(command_id) + "}");
    return true;
  }

  bool OnSetFocus(CefRefPtr<CefBrowser> browser, FocusSource source) override {
    (void)browser;
    auto view = FindView(view_id_);
    if (!view || view->destroying || !view->widget || !view->widget->GetWindow())
      return true;
    if (source == FOCUS_SOURCE_NAVIGATION && view->bar)
      return true;
    return false;
  }

  void OnTakeFocus(CefRefPtr<CefBrowser> browser, bool next) override {
    (void)browser;
    (void)next;
    auto view = FindView(view_id_);
    if (view)
      view->focused = false;
  }

  void OnGotFocus(CefRefPtr<CefBrowser> browser) override {
    (void)browser;
    auto view = FindView(view_id_);
    if (view)
      view->focused = true;
    Emit(view_id_, "{\"event\":\"focus\"}");
  }

 private:
  int view_id_;
  std::shared_ptr<ViewRecord> popup_;

  std::string WindowInstance(CefRefPtr<CefBrowser> browser) const {
    if (popup_)
      return popup_->opener_instance;
    auto view = CefBrowserView::GetForBrowser(browser);
    auto window = view ? view->GetWindow() : nullptr;
    auto record = window ? FindWindow(window->GetID()) : nullptr;
    return record ? record->instance : "";
  }

  CefRefPtr<CefMessageRouterBrowserSide> router_;
  std::unique_ptr<QueryHandler> queries_;
  IMPLEMENT_REFCOUNTING(Client);
};

cef_color_t NormalizeBackground(unsigned int color) {
  if (color == 0)
    return 0;
  return static_cast<cef_color_t>((color & 0x00FFFFFFu) | 0xFF000000u);
}

cef_color_t ResolveBackground(unsigned int color) {
  cef_color_t normalized = NormalizeBackground(color);
  return normalized ? normalized : g_background_color.load();
}

void ConfigureBrowserBackground(CefBrowserSettings& settings,
                                cef_color_t color,
                                bool transparent) {
  settings.javascript = STATE_ENABLED;
  settings.image_loading = STATE_ENABLED;
  if (!transparent && CefColorGetA(color) == 0xFF)
    settings.background_color = color;
}

void PaintViewBackground(CefRefPtr<CefView> view,
                         cef_color_t color,
                         bool transparent) {
  if (!view)
    return;
  if (transparent)
    view->SetBackgroundColor(0);
  else if (CefColorGetA(color) == 0xFF)
    view->SetBackgroundColor(color);
}

void ApplyViewDecorations(const std::shared_ptr<ViewRecord>& record) {
  if (!record || !record->widget)
    return;
#ifdef CL_CEF_HAS_CORNER_RADIUS
  record->widget->SetCornerRadius(record->corner_radius);
#endif
#ifdef CL_CEF_HAS_BACKGROUND_BLUR
  record->widget->SetBackgroundBlur(record->background_blur);
#endif
#ifdef CL_CEF_HAS_SAFE_AREA_INSETS
  if (record->safe_area_applied) {
    record->widget->SetSafeAreaInsets(
        record->safe_top, record->safe_left,
        record->safe_bottom, record->safe_right);
  }
#endif
}

CefSize WindowContentSize(CefRefPtr<CefWindow> window, int fallback_w, int fallback_h) {
  int w = fallback_w;
  int h = fallback_h;
  if (window) {
#if defined(OS_MAC) || defined(__APPLE__)
    id view = reinterpret_cast<id>(window->GetWindowHandle());
    if (view) {
      SEL sel = sel_registerName("bounds");
      CGRect bounds = CGRectZero;
#if defined(__aarch64__)
      using SendRect = CGRect (*)(id, SEL);
      bounds = reinterpret_cast<SendRect>(objc_msgSend)(view, sel);
#elif defined(__x86_64__)
      using SendRectStret = void (*)(CGRect*, id, SEL);
      reinterpret_cast<SendRectStret>(objc_msgSend_stret)(&bounds, view, sel);
#endif
      if (bounds.size.width > 0 && bounds.size.height > 0) {
        w = static_cast<int>(std::lround(bounds.size.width));
        h = static_cast<int>(std::lround(bounds.size.height));
      }
    }
#else
    CefRect client = window->GetBounds();
    if (client.width > 0)
      w = client.width;
    if (client.height > 0)
      h = client.height;
#endif
  }
  return CefSize(std::max(1, w), std::max(1, h));
}

void LayoutWindowViews(const std::shared_ptr<WindowRecord>& window);

void PaintWindowBackground(CefRefPtr<CefWindow> window) {
  cef_color_t color = g_background_color.load();
  if (window && CefColorGetA(color) == 0xFF)
    window->SetBackgroundColor(color);
}

class BrowserViewDelegate : public CefBrowserViewDelegate {
 public:
  BrowserViewDelegate(cef_runtime_style_t style, int view_id)
      : style_(style), view_id_(view_id) {}

  void OnThemeChanged(CefRefPtr<CefView> view) override {
    auto record = FindView(view_id_);
    if (record)
      PaintViewBackground(view, record->background_color, record->transparent_background);
  }

  // A Chrome window hosts one Chrome browser view. Further views (status,
  // message, prompt) must be Alloy or CEF refuses to add them.
  cef_runtime_style_t GetBrowserRuntimeStyle() override { return style_; }

  CefRefPtr<CefBrowserViewDelegate> GetDelegateForPopupBrowserView(
      CefRefPtr<CefBrowserView> browser_view,
      const CefBrowserSettings& settings,
      CefRefPtr<CefClient> client,
      bool is_devtools) override {
    (void)browser_view;
    (void)settings;
    (void)client;
    (void)is_devtools;
    return nullptr;
  }

  CefSize GetPreferredSize(CefRefPtr<CefView> view) override { return BarSize(view); }

  CefSize GetMinimumSize(CefRefPtr<CefView> view) override { return BarSize(view); }

  CefSize GetMaximumSize(CefRefPtr<CefView> view) override {
    (void)view;
    auto record = FindView(view_id_);
    if (!record)
      return CefSize();
    if (record->content_slot == 1 || record->content_slot == 2) {
      int width = record->side_width > 0 ? record->side_width : 0;
      return CefSize(width, 100000);
    }
    if (!record->bar)
      return CefSize();
    // Width may grow with the window. Height stays the bar height, so vh
    // units in the status document resolve against that strip.
    return CefSize(100000, record->bar_height);
  }

  int GetHeightForWidth(CefRefPtr<CefView> view, int width) override {
    (void)view;
    (void)width;
    auto record = FindView(view_id_);
    if (!record || !record->bar)
      return 0;
    return record->bar_height;
  }

  // Runs before OnBeforeClose. The browser is done; the view reference has to
  // be dropped after this callback returns, or the delegate is destroyed
  // while it is still on the stack.
  void OnBrowserDestroyed(CefRefPtr<CefBrowserView> browser_view,
                          CefRefPtr<CefBrowser> browser) override {
    (void)browser_view;
    auto record = FindView(view_id_);
    if (!record || !BrowserBelongsToView(record, browser))
      return;
    record->browser = nullptr;
    CefPostTask(TID_UI, new ClosureTask([record]() { DropView(record); }));
  }

 private:
  CefSize BarSize(CefRefPtr<CefView> view) const {
    (void)view;
    auto record = FindView(view_id_);
    if (!record)
      return CefSize();
    if (record->content_slot == 1 || record->content_slot == 2) {
      int width = record->side_width > 0 ? record->side_width : 0;
      return CefSize(width, 1);
    }
    if (!record->bar)
      return CefSize();
    return CefSize(1, record->bar_height);
  }

  cef_runtime_style_t style_;
  int view_id_;
  IMPLEMENT_REFCOUNTING(BrowserViewDelegate);
};

class WindowDelegate : public CefWindowDelegate {
 public:
  WindowDelegate(int id, int width, int height) : id_(id), width_(width), height_(height) {}

  // A Chrome-style window can host several Alloy browser views. An Alloy
  // window cannot, and Nyxt needs one view each for the page, status bar,
  // and message bar.
  cef_runtime_style_t GetWindowRuntimeStyle() override {
    return CEF_RUNTIME_STYLE_CHROME;
  }

  CefRect GetInitialBounds(CefRefPtr<CefWindow> window) override {
    (void)window;
    return CefRect(100, 100, width_, height_);
  }

  void OnWindowCreated(CefRefPtr<CefWindow> window) override {
    // Set the icon before the window is mapped. Chromium then installs its
    // product logo, so the host icon is applied again on later turns.
    PaintWindowBackground(window);
    if (auto record = FindWindow(id_))
      ApplyHostIdentity(window, record->instance);
    if (window) {
      window->SetID(id_);
      window->Show();
    }
    int id = id_;
    CefPostTask(TID_UI, new ClosureTask([id]() {
                  if (auto record = FindWindow(id))
                    ApplyHostIdentity(record->window, record->instance);
                }));
    CefPostDelayedTask(TID_UI,
                       new ClosureTask([id]() {
                         if (auto record = FindWindow(id))
                           ApplyHostIdentity(record->window, record->instance);
                       }),
                       300);
  }

  void OnThemeColorsChanged(CefRefPtr<CefWindow> window, bool chrome_theme) override {
    (void)chrome_theme;
    PaintWindowBackground(window);
  }

  void OnWindowDestroyed(CefRefPtr<CefWindow> window) override {
    (void)window;
    Emit(id_, "{\"event\":\"close\"}");
  }

  void OnLayoutChanged(CefRefPtr<CefView> view, const CefRect& new_bounds) override {
    (void)view;
    if (auto record = FindWindow(id_)) {
      if (new_bounds.width > 0 && new_bounds.height > 0) {
        record->width = new_bounds.width;
        record->height = new_bounds.height;
        LayoutWindowViews(record);
      }
    }
  }

  void OnWindowBoundsChanged(CefRefPtr<CefWindow> window, const CefRect& new_bounds) override {
    (void)window;
    // SetBounds from a resize listener calls back into this method. A nested
    // emit runs that listener again and overflows the UI thread.
    if (auto record = FindWindow(id_)) {
      CefSize content = WindowContentSize(record->window, new_bounds.width, new_bounds.height);
      record->width = content.width;
      record->height = content.height;
      LayoutWindowViews(record);
    }
    if (emitting_bounds_)
      return;
    emitting_bounds_ = true;
    Emit(id_,
         std::string("{\"event\":\"resize\",\"x\":") + std::to_string(new_bounds.x) +
             ",\"y\":" + std::to_string(new_bounds.y) +
             ",\"width\":" + std::to_string(new_bounds.width) +
             ",\"height\":" + std::to_string(new_bounds.height) + "}");
    emitting_bounds_ = false;
  }

  void OnWindowFullscreenTransition(CefRefPtr<CefWindow> window, bool is_completed) override {
    (void)window;
    (void)is_completed;
    if (auto record = FindWindow(id_)) {
      CefSize content = WindowContentSize(record->window, record->width, record->height);
      record->width = content.width;
      record->height = content.height;
      LayoutWindowViews(record);
    }
  }

  bool CanClose(CefRefPtr<CefWindow> window) override {
    (void)window;
    auto record = FindWindow(id_);
    if (!record || record->allow_close)
      return true;
    int id = id_;
    CefPostTask(TID_UI, new ClosureTask([id]() {
                  Emit(id, "{\"event\":\"close-request\"}");
                }));
    return false;
  }

 private:
  int id_;
  int width_;
  int height_;
  bool emitting_bounds_ = false;
  IMPLEMENT_REFCOUNTING(WindowDelegate);
};

class BrowserApp : public CefApp, public CefBrowserProcessHandler {
 public:
  void OnRegisterCustomSchemes(CefRawPtr<CefSchemeRegistrar> registrar) override {
    cl_cef_register_schemes(registrar);
  }

  CefRefPtr<CefBrowserProcessHandler> GetBrowserProcessHandler() override { return this; }

  void OnContextInitialized() override {
    CefRefPtr<CefRequestContext> context = CefRequestContext::GetGlobalContext();
    if (!context)
      return;
    const std::pair<const char*, std::vector<cef_content_setting_types_t>> lists[] = {
        {"cl-cef-notification-origins", {CEF_CONTENT_SETTING_TYPE_NOTIFICATIONS}},
        {"cl-cef-media-origins",
         {CEF_CONTENT_SETTING_TYPE_MEDIASTREAM_MIC, CEF_CONTENT_SETTING_TYPE_MEDIASTREAM_CAMERA}}};
    for (const auto& list : lists) {
      std::stringstream origins(
          CefCommandLine::GetGlobalCommandLine()->GetSwitchValue(list.first).ToString());
      std::string origin;
      while (std::getline(origins, origin, ','))
        if (!origin.empty())
          for (cef_content_setting_types_t type : list.second)
            context->SetContentSetting(origin + "/", origin + "/", type,
                                       CEF_CONTENT_SETTING_VALUE_ALLOW);
    }
  }

  // The browser command line disables the crash handler. Child processes are
  // launched with it turned back on, and that handler is meant to outlive the
  // browser, so it is still running after Nyxt has exited.
  void OnBeforeChildProcessLaunch(CefRefPtr<CefCommandLine> command_line) override {
    if (!command_line)
      return;
    command_line->RemoveSwitch("enable-crash-reporter");
    command_line->AppendSwitch("disable-breakpad");
    command_line->AppendSwitch("disable-crash-reporter");
    command_line->AppendSwitch("disable-in-process-stack-traces");
  }

 private:
  IMPLEMENT_REFCOUNTING(BrowserApp);
};

void RememberArgs(int argc, char** argv) {
  g_args.clear();
  g_args.reserve(static_cast<std::size_t>(argc));
  for (int i = 0; i < argc; ++i)
    g_args.emplace_back(argv && argv[i] ? argv[i] : "");
  g_argv.clear();
  g_argv.reserve(g_args.size());
  for (std::string& argument : g_args)
    g_argv.push_back(argument.data());
}

// CefShutdown returns while the helpers are still running when this process
// stays up, which is what a REPL quit does. The zygote leaves our process
// group, and a helper whose parent has already exited is reparented to this
// process (see the child-subreaper set before CefInitialize). Walk that tree
// and signal it. A second pass catches helpers that get reparented by the
// first.
void ReapHelpers() {
#if !defined(_WIN32)
  const pid_t self = getpid();
  for (int pass = 0; pass < 4; ++pass) {
    std::unordered_map<pid_t, std::vector<pid_t>> children;
    std::vector<pid_t> helpers;
#if defined(__APPLE__)
    int byte_count = proc_listpids(PROC_ALL_PIDS, 0, nullptr, 0);
    if (byte_count <= 0)
      return;
    std::vector<pid_t> pids(static_cast<size_t>(byte_count) / sizeof(pid_t) + 64, 0);
    int filled = proc_listpids(
        PROC_ALL_PIDS, 0, pids.data(), static_cast<int>(pids.size() * sizeof(pid_t)));
    if (filled <= 0)
      return;
    size_t pid_count = static_cast<size_t>(filled) / sizeof(pid_t);
    for (size_t i = 0; i < pid_count; ++i) {
      pid_t pid = pids[i];
      if (pid <= 0 || pid == self)
        continue;
      struct proc_bsdinfo info;
      if (proc_pidinfo(pid, PROC_PIDTBSDINFO, 0, &info, sizeof info) ==
          static_cast<int>(sizeof info)) {
        pid_t parent = static_cast<pid_t>(info.pbi_ppid);
        if (parent > 0)
          children[parent].push_back(pid);
      }
      char path[PROC_PIDPATHINFO_MAXSIZE];
      if (proc_pidpath(pid, path, sizeof path) > 0) {
        if (std::strstr(path, "cl-cef-helper") != nullptr ||
            std::strstr(path, " Helper") != nullptr) {
          helpers.push_back(pid);
        }
      }
    }
#else
    DIR* proc = opendir("/proc");
    if (!proc)
      return;
    while (dirent* entry = readdir(proc)) {
      if (entry->d_name[0] < '1' || entry->d_name[0] > '9')
        continue;
      pid_t pid = static_cast<pid_t>(std::atoi(entry->d_name));
      if (pid <= 0 || pid == self)
        continue;
      std::string dir = std::string("/proc/") + entry->d_name;
      FILE* status = std::fopen((dir + "/status").c_str(), "r");
      pid_t parent = 0;
      if (status) {
        char line[256];
        while (std::fgets(line, sizeof line, status)) {
          if (std::strncmp(line, "PPid:", 5) == 0) {
            parent = static_cast<pid_t>(std::atoi(line + 5));
            break;
          }
        }
        std::fclose(status);
      }
      if (parent > 0)
        children[parent].push_back(pid);
      char exe[4096];
      ssize_t length = ::readlink((dir + "/exe").c_str(), exe, sizeof exe - 1);
      bool helper = false;
      if (length > 0) {
        exe[length] = '\0';
        helper = std::strstr(exe, "cl-cef-helper") != nullptr;
      }
      if (!helper) {
        FILE* command = std::fopen((dir + "/cmdline").c_str(), "r");
        if (command) {
          char buffer[4096];
          size_t count = std::fread(buffer, 1, sizeof buffer - 1, command);
          for (size_t i = 0; i < count; ++i) {
            if (buffer[i] == '\0')
              buffer[i] = ' ';
          }
          buffer[count] = '\0';
          helper = std::strstr(buffer, "cl-cef-helper") != nullptr;
          std::fclose(command);
        }
      }
      if (helper)
        helpers.push_back(pid);
    }
    closedir(proc);
#endif
    std::vector<pid_t> pending{self};
    std::vector<pid_t> victims;
    for (size_t index = 0; index < pending.size(); ++index) {
      auto found = children.find(pending[index]);
      if (found == children.end())
        continue;
      for (pid_t child : found->second) {
        pending.push_back(child);
        for (pid_t helper : helpers) {
          if (helper == child)
            victims.push_back(child);
        }
      }
    }
    if (victims.empty())
      return;
    for (pid_t pid : victims)
      ::kill(pid, SIGKILL);
    for (pid_t pid : victims)
      ::waitpid(pid, nullptr, WNOHANG);
    ::usleep(20 * 1000);
  }
#endif
}

}  // namespace

extern "C" {

void cl_cef_response_set(cl_cef_response* response,
                         const char* data,
                         size_t size,
                         const char* mime_type,
                         int status,
                         const char* status_text,
                         const char* headers) {
  if (!response)
    return;
  if (data && size)
    response->data.assign(data, size);
  else
    response->data.clear();
  response->mime = mime_type && *mime_type ? mime_type : "text/html";
  response->status = status > 0 ? status : 200;
  response->status_text = status_text && *status_text ? status_text : "OK";
  response->headers = headers ? headers : "";
}

void cl_cef_set_event_callback(cl_cef_event_callback callback) { g_event_cb.store(callback); }

void cl_cef_set_scheme_callback(cl_cef_scheme_callback callback) { g_scheme_cb.store(callback); }

int cl_cef_scheme_pump(void) {
  std::shared_ptr<SchemeJob> job;
  {
    std::unique_lock<std::mutex> lock(g_scheme_mu);
    g_scheme_cv.wait(lock, [] { return g_scheme_stop.load() || !g_scheme_queue.empty(); });
    if (g_scheme_queue.empty())
      return 0;
    job = std::move(g_scheme_queue.front());
    g_scheme_queue.pop();
  }
  cl_cef_scheme_callback callback = g_scheme_cb.load();
  if (callback && job) {
    try {
      callback(job->scheme.c_str(), job->url.c_str(), &job->response);
    } catch (...) {
      job->response.status = 500;
      job->response.status_text = "Error";
      job->response.mime = "text/plain";
      job->response.data = "scheme handler failed";
    }
  }
  if (job) {
    // Publish the body before Continue. GetResponseHeaders locks this mutex.
    job->mu.lock();
    job->mu.unlock();
    if (job->async)
      PostCefCallback(job->async, false);
    try {
      job->done.set_value();
    } catch (...) {
    }
  }
  return 1;
}

void cl_cef_scheme_stop(void) {
  std::lock_guard<std::mutex> lock(g_scheme_mu);
  g_scheme_stop.store(true);
  while (!g_scheme_queue.empty()) {
    auto pending = g_scheme_queue.front();
    g_scheme_queue.pop();
    if (pending->async)
      PostCefCallback(pending->async, true);
    try {
      pending->done.set_value();
    } catch (...) {
    }
  }
  g_scheme_cv.notify_all();
}

void cl_cef_request_decision_set(cl_cef_request_decision* decision,
                                 int block,
                                 const char* css) {
  if (!decision)
    return;
  decision->block = block ? 1 : 0;
  decision->css = css ? css : "";
  decision->replacements.clear();
}

void cl_cef_request_decision_replace(cl_cef_request_decision* decision,
                                     const char* replacements) {
  if (!decision)
    return;
  decision->replacements = replacements ? replacements : "";
}

void cl_cef_set_request_callback(cl_cef_request_callback callback) {
  g_request_stop.store(false);
  g_request_cb.store(callback);
  g_request_cv.notify_all();
}

int cl_cef_request_pump(void) {
  std::shared_ptr<RequestJob> job;
  {
    std::unique_lock<std::mutex> lock(g_request_mu);
    g_request_cv.wait(lock, [] { return g_request_stop.load() || !g_request_queue.empty(); });
    if (g_request_queue.empty())
      return 0;
    job = std::move(g_request_queue.front());
    g_request_queue.pop();
  }
  cl_cef_request_callback callback = g_request_cb.load();
  if (callback && job) {
    try {
      callback(job->url.c_str(), job->document_url.c_str(), job->type.c_str(), &job->decision);
    } catch (...) {
      job->decision.block = 0;
      job->decision.css.clear();
      job->decision.replacements.clear();
    }
  }
  if (job) {
    try {
      FinishRequest(job);
    } catch (...) {
      job->decision.block = 0;
      job->decision.replacements.clear();
      if (!job->settled.load())
        FinishRequest(job);
    }
    try {
      job->done.set_value();
    } catch (...) {
    }
  }
  return 1;
}

void cl_cef_request_stop(void) {
  std::lock_guard<std::mutex> lock(g_request_mu);
  g_request_stop.store(true);
  while (!g_request_queue.empty()) {
    std::shared_ptr<RequestJob> job = g_request_queue.front();
    g_request_queue.pop();
    FinishRequest(job);
    job->done.set_value();
  }
  g_request_cv.notify_all();
}

void cl_cef_adblock_reset_cosmetic(void) { ResetCosmetic(); }

#if defined(OS_MAC) || defined(__APPLE__)
#if defined(__OBJC_BOOL_IS_BOOL) && __OBJC_BOOL_IS_BOOL
constexpr const char* kObjcBoolGetterTypes = "B@:";
constexpr const char* kObjcBoolSetterTypes = "v@:B";
constexpr const char* kObjcBoolAppArgTypes = "B@:@";
#else
constexpr const char* kObjcBoolGetterTypes = "c@:";
constexpr const char* kObjcBoolSetterTypes = "v@:c";
constexpr const char* kObjcBoolAppArgTypes = "c@:@";
#endif

thread_local BOOL g_handling_send_event = NO;
IMP g_original_send_event = nullptr;

BOOL ClCefIsHandlingSendEvent(id, SEL) { return g_handling_send_event; }

void ClCefSetHandlingSendEvent(id, SEL, BOOL handling) {
  g_handling_send_event = handling;
}

void ClCefSendEvent(id self, SEL cmd, id event) {
  struct ScopedHandlingSendEvent {
    BOOL previous;
    ScopedHandlingSendEvent() : previous(g_handling_send_event) {
      g_handling_send_event = YES;
    }
    ~ScopedHandlingSendEvent() { g_handling_send_event = previous; }
  } scope;
  if (g_original_send_event) {
    reinterpret_cast<void (*)(id, SEL, id)>(g_original_send_event)(self, cmd, event);
  }
}

void ClCefTerminate(id, SEL, id) { ::kill(::getpid(), SIGTERM); }

BOOL ClCefSupportsSecureRestorableState(id, SEL, id) { return YES; }

Protocol* EnsureObjcProtocol(const char* name, Protocol* parent) {
  if (Protocol* existing = objc_getProtocol(name))
    return existing;
  Protocol* created = objc_allocateProtocol(name);
  if (!created)
    return nullptr;
  if (parent)
    protocol_addProtocol(created, parent);
  objc_registerProtocol(created);
  return created;
}

void InstallCrAppProtocol(Class ns_application) {
  static std::once_flag installed;
  std::call_once(installed, [ns_application]() {
    Protocol* cr_app = EnsureObjcProtocol("CrAppProtocol", nullptr);
    Protocol* cr_ctrl = EnsureObjcProtocol("CrAppControlProtocol", cr_app);
    Protocol* cef_app = EnsureObjcProtocol("CefAppProtocol", cr_ctrl);
    if (cr_app)
      class_addProtocol(ns_application, cr_app);
    if (cr_ctrl)
      class_addProtocol(ns_application, cr_ctrl);
    if (cef_app)
      class_addProtocol(ns_application, cef_app);
    class_addMethod(ns_application,
                    sel_registerName("isHandlingSendEvent"),
                    reinterpret_cast<IMP>(&ClCefIsHandlingSendEvent),
                    kObjcBoolGetterTypes);
    class_addMethod(ns_application,
                    sel_registerName("setHandlingSendEvent:"),
                    reinterpret_cast<IMP>(&ClCefSetHandlingSendEvent),
                    kObjcBoolSetterTypes);
    if (Method send_event =
            class_getInstanceMethod(ns_application, sel_registerName("sendEvent:"))) {
      g_original_send_event = method_setImplementation(
          send_event, reinterpret_cast<IMP>(&ClCefSendEvent));
    }
    if (Method terminate =
            class_getInstanceMethod(ns_application, sel_registerName("terminate:"))) {
      method_setImplementation(terminate, reinterpret_cast<IMP>(&ClCefTerminate));
    } else {
      class_addMethod(ns_application,
                      sel_registerName("terminate:"),
                      reinterpret_cast<IMP>(&ClCefTerminate),
                      "v@:@");
    }
  });
}

void EnsureNSApplicationDelegate(id app) {
  using SendId = id (*)(id, SEL);
  using SendClass = id (*)(Class, SEL);
  using SendSet = void (*)(id, SEL, id);
  if (reinterpret_cast<SendId>(objc_msgSend)(app, sel_registerName("delegate")))
    return;
  Class delegate_class = objc_getClass("ClCefAppDelegate");
  if (!delegate_class) {
    Class ns_object = objc_getClass("NSObject");
    if (!ns_object)
      return;
    delegate_class = objc_allocateClassPair(ns_object, "ClCefAppDelegate", 0);
    if (!delegate_class)
      return;
    class_addMethod(delegate_class,
                    sel_registerName("applicationSupportsSecureRestorableState:"),
                    reinterpret_cast<IMP>(&ClCefSupportsSecureRestorableState),
                    kObjcBoolAppArgTypes);
    objc_registerClassPair(delegate_class);
  }
  id alloc_obj =
      reinterpret_cast<SendClass>(objc_msgSend)(delegate_class, sel_registerName("alloc"));
  if (!alloc_obj)
    return;
  id delegate = reinterpret_cast<SendId>(objc_msgSend)(alloc_obj, sel_registerName("init"));
  if (!delegate)
    return;
  reinterpret_cast<SendSet>(objc_msgSend)(app, sel_registerName("setDelegate:"), delegate);
}

// AppKit refuses NSWindow off the process main thread. CEF Views creates
// NSWindows, so CefInitialize / CefRunMessageLoop must run there. Create the
// shared application object before Chromium touches AppKit.
void EnsureNSApplication() {
  Class ns_application = objc_getClass("NSApplication");
  if (!ns_application)
    return;
  InstallCrAppProtocol(ns_application);
  using SendClass = id (*)(Class, SEL);
  using SendIdInt = id (*)(id, SEL, long);
  id app = reinterpret_cast<SendClass>(objc_msgSend)(
      ns_application, sel_registerName("sharedApplication"));
  if (!app)
    return;
  EnsureNSApplicationDelegate(app);
  // NSApplicationActivationPolicyRegular = 0
  reinterpret_cast<SendIdInt>(objc_msgSend)(
      app, sel_registerName("setActivationPolicy:"), 0);
}
#endif

int cl_cef_initialize(int argc,
                      char** argv,
                      const char* subprocess_path,
                      const char* cache_path,
                      const char* resources_dir_path,
                      const char* locales_dir_path,
                      const char* user_agent,
                      const char* schemes,
                      int no_sandbox,
                      int remote_debugging_port) {
#if defined(OS_WIN)
  (void)argc;
  (void)argv;
  (void)subprocess_path;
  (void)cache_path;
  (void)resources_dir_path;
  (void)locales_dir_path;
  (void)user_agent;
  (void)schemes;
  (void)no_sandbox;
  (void)remote_debugging_port;
  return 0;
#else
  cl_cef_note_schemes(schemes);
  cl_cef_note_schemes_from_argv(argc, argv);
  MaskFpTraps();
  cl_cef_write_scheme_file(cache_path);
  RememberArgs(argc, argv);
  CefMainArgs main_args(static_cast<int>(g_argv.size()), g_argv.data());
  CefRefPtr<BrowserApp> app = new BrowserApp();
  int subprocess = CefExecuteProcess(main_args, app, nullptr);
  if (subprocess >= 0)
    std::_Exit(subprocess);

#if defined(__linux__)
  // Orphans from the zygote must stay descendants of this process. Otherwise
  // a REPL quit, which does not exit Lisp, loses them to init and they keep
  // running.
  prctl(PR_SET_CHILD_SUBREAPER, 1);
#endif
#if defined(OS_MAC) || defined(__APPLE__)
  EnsureNSApplication();
#endif

  CefSettings settings;
  settings.no_sandbox = no_sandbox ? 1 : 0;
  cef_color_t background = g_background_color.load();
  if (CefColorGetA(background) == 0xFF)
    settings.background_color = background;
  settings.windowless_rendering_enabled = 0;
  settings.persist_session_cookies = 1;
  settings.log_severity = LOGSEVERITY_WARNING;
  if (remote_debugging_port > 0)
    settings.remote_debugging_port = remote_debugging_port;
  if (subprocess_path && *subprocess_path)
    CefString(&settings.browser_subprocess_path) = subprocess_path;
  if (cache_path && *cache_path) {
    g_root_cache_path = cache_path;
    RemoveIsolatedViewCaches(g_root_cache_path);
    CefString(&settings.root_cache_path) = cache_path;
    CefString(&settings.cache_path) = std::string(cache_path) + "/cache";
  }
  if (resources_dir_path && *resources_dir_path)
    CefString(&settings.resources_dir_path) = resources_dir_path;
  if (locales_dir_path && *locales_dir_path)
    CefString(&settings.locales_dir_path) = locales_dir_path;
  if (user_agent && *user_agent)
    CefString(&settings.user_agent) = user_agent;
  if (!CefInitialize(main_args, settings, app, nullptr))
    return 0;
  g_scheme_names.clear();
  for (const auto& scheme : cl_cef_parse_schemes(schemes))
    g_scheme_names.push_back(scheme.name);
  RegisterSchemeFactories(nullptr);
  g_initialized.store(true);
  return 1;
#endif
}

void cl_cef_run_message_loop(cl_cef_ready_callback ready) {
  MaskFpTraps();
  if (!g_initialized.load())
    return;
  if (ready)
    CefPostTask(TID_UI, new ClosureTask([ready]() { ready(); }));
  CefRunMessageLoop();
  g_loop_done.store(true);
  std::fprintf(stderr, "cl-cef message loop returned\n");
  std::fflush(stderr);
}

void cl_cef_prepare_shutdown(void) { BeginShutdown(); }

void cl_cef_quit_message_loop(void) {
  std::fprintf(stderr, "cl-cef quit message loop\n");
  std::fflush(stderr);
  if (g_initialized.load())
    CefQuitMessageLoop();
}

void cl_cef_post(cl_cef_task_callback callback) {
  if (!callback || !g_initialized.load())
    return;
  // Always queue. An inline call re-enters CEF from the callback that posted
  // the task, which is how resize listeners overflow the UI thread.
  CefPostTask(TID_UI, new ClosureTask([callback]() { callback(); }));
}

void cl_cef_shutdown(void) {
  if (g_initialized.exchange(false)) {
    // Browsers are already closed. Dropping the view widgets here deadlocks:
    // their destructors wait on the message loop, which has returned.
    CefShutdown();
    RemoveIsolatedViewCaches(g_root_cache_path);
  }
  // The helpers outlive CefShutdown when the Lisp process keeps running.
  ReapHelpers();
}

void cl_cef_reap_helpers(void) { ReapHelpers(); }

int cl_cef_on_ui_thread(void) { return CefCurrentlyOn(TID_UI) ? 1 : 0; }

void cl_cef_clear_http_cache(void) {
  if (!g_initialized.load())
    return;
  CallUI([]() {
    std::vector<CefRefPtr<CefRequestContext>> contexts;
    if (CefRefPtr<CefRequestContext> global = CefRequestContext::GetGlobalContext())
      contexts.push_back(global);
    {
      std::lock_guard<std::mutex> lock(g_mu);
      for (const auto& entry : g_views) {
        const auto& record = entry.second;
        if (record && record->isolated && record->context)
          contexts.push_back(record->context);
      }
    }
    CefRefPtr<CefCompletionCallback> callback = new NoopCompletion();
    for (const auto& context : contexts)
      context->ClearHttpCache(callback);
  });
}

void cl_cef_string_free(char* string) { std::free(string); }

void cl_cef_set_download_directory(const char* path) {
  g_download_directory = path ? path : "";
}

void cl_cef_add_app_icon_png(float scale_factor, const void* png, size_t size) {
  RememberAppIcon(scale_factor, png, size);
}

void cl_cef_set_window_class(const char* name) { RememberWindowClass(name); }

int cl_cef_window_create(int width, int height, const char* title,
                         const char* instance) {
  int id = AllocateId();
  auto record = std::make_shared<WindowRecord>();
  record->id = id;
  record->width = width > 0 ? width : 1600;
  record->height = height > 0 ? height : 1200;
  record->title = title ? title : "Nyxt";
  record->instance = instance ? instance : "";
  {
    std::lock_guard<std::mutex> lock(g_mu);
    g_windows[id] = record;
  }
  CallUI([&]() {
    record->delegate = new WindowDelegate(id, record->width, record->height);
    record->window = CefWindow::CreateTopLevelWindow(record->delegate);
    if (record->window) {
#ifdef CL_CEF_HAS_CLEAR_LAYOUT
      record->window->ClearLayout();
#else
      // Vertical stack: the flexible page, then the fixed bars. Without this,
      // a browser view's preferred size is the whole window and Chrome parks
      // it at the top.
      CefBoxLayoutSettings settings;
      settings.horizontal = 0;
      settings.between_child_spacing = 0;
      settings.default_flex = 0;
      settings.cross_axis_alignment = CEF_AXIS_ALIGNMENT_STRETCH;
      record->layout = record->window->SetToBoxLayout(settings);
#endif
      record->window->SetTitle(record->title);
      record->window->Show();
      CefSize content = WindowContentSize(record->window, record->width, record->height);
      record->width = content.width;
      record->height = content.height;
      ApplyHostIdentity(record->window, record->instance);
    }
  });
  if (!record->window) {
    std::lock_guard<std::mutex> lock(g_mu);
    g_windows.erase(id);
    return 0;
  }
  return id;
}

void cl_cef_window_close(int id) {
  auto record = FindWindow(id);
  if (record)
    record->allow_close = true;
  CallUI([&]() {
    if (record && record->matte) {
      if (CefRefPtr<CefView> parent = record->matte->GetParentView()) {
        if (auto panel = parent->AsPanel())
          panel->RemoveChildView(record->matte);
      }
      record->matte = nullptr;
    }
    if (record && record->window) {
      UnmapNativeWindow(record->window);
      record->window->Close();
    }
  });
  std::lock_guard<std::mutex> lock(g_mu);
  g_windows.erase(id);
}

void cl_cef_window_set_instance(int id, const char* instance) {
  auto record = FindWindow(id);
  CallUI([&]() {
    if (record && record->window) {
      record->instance = instance ? instance : "";
      ApplyHostIdentity(record->window, record->instance);
    }
  });
}

void cl_cef_window_set_title(int id, const char* title) {
  auto record = FindWindow(id);
  CallUI([&]() {
    if (record && record->window && title)
      record->window->SetTitle(title);
  });
}

char* cl_cef_window_get_title(int id) {
  auto record = FindWindow(id);
  std::string title = CallUI([&]() {
    return record && record->window ? record->window->GetTitle().ToString() : std::string();
  });
  return Dup(title);
}

void cl_cef_window_fullscreen(int id, int on) {
  auto record = FindWindow(id);
  CallUI([&]() {
    if (record && record->window)
      record->window->SetFullscreen(on != 0);
  });
}

void cl_cef_window_maximize(int id) {
  auto record = FindWindow(id);
  CallUI([&]() {
    if (record && record->window)
      record->window->Maximize();
  });
}

void cl_cef_window_restore(int id) {
  auto record = FindWindow(id);
  CallUI([&]() {
    if (record && record->window)
      record->window->Restore();
  });
}

void cl_cef_window_focus(int id) {
  auto record = FindWindow(id);
  CallUI([&]() {
    if (!record || !record->window)
      return;
    record->window->Show();
    record->window->Activate();
    record->window->BringToTop();
  });
}

int cl_cef_window_is_focused(int id) {
  auto record = FindWindow(id);
  return CallUI([&]() { return record && record->window && record->window->IsActive() ? 1 : 0; });
}

void cl_cef_window_bounds(int id, int* x, int* y, int* width, int* height) {
  auto record = FindWindow(id);
  CefRect bounds = CallUI([&]() {
    return record && record->window ? record->window->GetBounds() : CefRect();
  });
  if (x) *x = bounds.x;
  if (y) *y = bounds.y;
  if (width) *width = bounds.width;
  if (height) *height = bounds.height;
}

void cl_cef_window_content_bounds(int id, int* x, int* y, int* width, int* height) {
  // GetClientAreaBoundsInScreen faults once a browser view has been added.
  auto record = FindWindow(id);
  if (x) *x = 0;
  if (y) *y = 0;
  if (width) *width = record ? record->width : 0;
  if (height) *height = record ? record->height : 0;
}

void cl_cef_window_set_bounds(int id, int x, int y, int width, int height) {
  auto record = FindWindow(id);
  CallUI([&]() {
    if (record && record->window)
      record->window->SetBounds(CefRect(x, y, width, height));
  });
}

std::shared_ptr<WindowRecord> FindWindowByWidget(CefRefPtr<CefWindow> window) {
  if (!window)
    return nullptr;
  std::lock_guard<std::mutex> lock(g_mu);
  for (const auto& entry : g_windows) {
    if (entry.second && entry.second->window && entry.second->window->IsSame(window))
      return entry.second;
  }
  return nullptr;
}

int ContentSlotOf(CefRefPtr<CefView> widget) {
  if (!widget)
    return 0;
  std::lock_guard<std::mutex> lock(g_mu);
  for (const auto& entry : g_views) {
    const auto& record = entry.second;
    if (record && record->widget && record->widget->IsSame(widget))
      return record->content_slot;
  }
  return 0;
}

void EnsureContentRow(const std::shared_ptr<WindowRecord>& window) {
  if (!window || !window->window || window->content)
    return;
  window->content = CefPanel::CreatePanel(nullptr);
  CefBoxLayoutSettings settings;
  settings.horizontal = 1;
  settings.between_child_spacing = 0;
  settings.default_flex = 0;
  settings.cross_axis_alignment = CEF_AXIS_ALIGNMENT_STRETCH;
  window->content_layout = window->content->SetToBoxLayout(settings);
  window->window->AddChildViewAt(window->content, 0);
  if (window->layout)
    window->layout->SetFlexForView(window->content, 1);
}

int CountContentSlot(const std::shared_ptr<WindowRecord>& window, int slot,
                    CefRefPtr<CefView> except) {
  int count = static_cast<int>(window->content->GetChildViewCount());
  int total = 0;
  for (int i = 0; i < count; ++i) {
    CefRefPtr<CefView> child = window->content->GetChildViewAt(i);
    if (except && child->IsSame(except))
      continue;
    if (ContentSlotOf(child) == slot)
      ++total;
  }
  return total;
}

int ContentChildIndex(const std::shared_ptr<WindowRecord>& window, CefRefPtr<CefView> widget) {
  int count = static_cast<int>(window->content->GetChildViewCount());
  for (int i = 0; i < count; ++i) {
    if (window->content->GetChildViewAt(i)->IsSame(widget))
      return i;
  }
  return -1;
}

bool OnRequestedSide(const std::shared_ptr<WindowRecord>& window,
                     const std::shared_ptr<ViewRecord>& view) {
  int index = ContentChildIndex(window, view->widget);
  if (index < 0)
    return false;
  int count = static_cast<int>(window->content->GetChildViewCount());
  if (view->content_slot == 1) {
    for (int i = 0; i < index; ++i) {
      if (ContentSlotOf(window->content->GetChildViewAt(i)) != 1)
        return false;
    }
    return true;
  }
  if (view->content_slot == 2) {
    for (int i = index + 1; i < count; ++i) {
      if (ContentSlotOf(window->content->GetChildViewAt(i)) != 2)
        return false;
    }
    return true;
  }
  for (int i = 0; i < index; ++i) {
    if (ContentSlotOf(window->content->GetChildViewAt(i)) != 1)
      return false;
  }
  for (int i = index + 1; i < count; ++i) {
    if (ContentSlotOf(window->content->GetChildViewAt(i)) != 2)
      return false;
  }
  return true;
}

int ContentIndex(const std::shared_ptr<WindowRecord>& window,
                 const std::shared_ptr<ViewRecord>& view,
                 bool in_content) {
  if (view->content_slot == 2) {
    int count = static_cast<int>(window->content->GetChildViewCount());
    return in_content ? std::max(0, count - 1) : count;
  }
  return CountContentSlot(window, 1, view->widget);
}

void EraseId(std::vector<int>& ids, int id) {
  ids.erase(std::remove(ids.begin(), ids.end(), id), ids.end());
}

void DetachFromWindowSlots(const std::shared_ptr<WindowRecord>& window, int view_id) {
  if (!window)
    return;
  if (window->page_view_id == view_id)
    window->page_view_id = 0;
  EraseId(window->left_view_ids, view_id);
  EraseId(window->right_view_ids, view_id);
  EraseId(window->bar_view_ids, view_id);
}

void EnsureWindowChild(CefRefPtr<CefWindow> win, CefRefPtr<CefView> child) {
  if (!win || !child)
    return;
  CefRefPtr<CefView> parent = child->GetParentView();
  if (parent && parent->IsSame(win))
    return;
  if (parent) {
    if (auto panel = parent->AsPanel())
      panel->RemoveChildView(child);
  }
  win->AddChildView(child);
}

void RemoveWindowChild(CefRefPtr<CefView> child) {
  if (!child)
    return;
  if (CefRefPtr<CefView> parent = child->GetParentView()) {
    if (auto panel = parent->AsPanel())
      panel->RemoveChildView(child);
  }
}

extern "C++" {
namespace {

void LayoutWindowViews(const std::shared_ptr<WindowRecord>& window) {
#ifdef CL_CEF_HAS_CLEAR_LAYOUT
  if (!window || !window->window || window->laying_out)
    return;
  window->laying_out = true;
  CefSize content = WindowContentSize(window->window, window->width, window->height);
  int win_w = content.width;
  int win_h = content.height;
  window->width = win_w;
  window->height = win_h;

  std::vector<CefRefPtr<CefView>> z_order;

  if (window->page_view_id > 0) {
    if (auto page = FindView(window->page_view_id)) {
      if (page->widget && !page->destroying) {
        EnsureWindowChild(window->window, page->widget);
        page->widget->SetInsets(CefInsets(0, 0, 0, 0));
        page->widget->SetVisible(true);
        page->widget->SetFocusable(true);
        page->x = 0;
        page->y = 0;
        page->width = win_w;
        page->height = win_h;
        page->widget->SetBounds(CefRect(0, 0, win_w, win_h));
        ApplyViewDecorations(page);
        z_order.push_back(page->widget);
      }
    }
  }

  int bottom_cursor = win_h;
  for (int i = static_cast<int>(window->bar_view_ids.size()) - 1; i >= 0; --i) {
    auto bar = FindView(window->bar_view_ids[static_cast<size_t>(i)]);
    if (!bar || !bar->widget || bar->destroying)
      continue;
    EnsureWindowChild(window->window, bar->widget);
    bar->widget->SetFocusable(true);
    bar->widget->SetInsets(CefInsets(0, 0, 0, 0));
    if (bar->bar_height <= 0) {
      bar->widget->SetVisible(false);
      bar->x = 0;
      bar->y = bottom_cursor;
      bar->width = win_w;
      bar->height = 0;
    } else {
      int slot_h = bar->bar_height;
      int slot_y = bottom_cursor - slot_h;
      bottom_cursor = slot_y;
      bar->x = 0;
      bar->y = slot_y;
      bar->width = win_w;
      bar->height = slot_h;
      int bx = bar->inset_left;
      int by = slot_y + bar->inset_top;
      int bw = std::max(1, win_w - bar->inset_left - bar->inset_right);
      int bh = std::max(1, slot_h - bar->inset_top - bar->inset_bottom);
      bar->widget->SetVisible(true);
      bar->widget->SetBounds(CefRect(bx, by, bw, bh));
      ApplyViewDecorations(bar);
    }
  }

  int panel_bottom = std::max(1, bottom_cursor);
  int left_cursor = 0;
  for (int panel_id : window->left_view_ids) {
    auto panel = FindView(panel_id);
    if (!panel || !panel->widget || panel->destroying)
      continue;
    if (panel->side_width <= 0) {
      RemoveWindowChild(panel->widget);
      panel->widget->SetVisible(false);
      panel->width = 0;
      continue;
    }
    EnsureWindowChild(window->window, panel->widget);
    panel->widget->SetFocusable(true);
    panel->widget->SetInsets(CefInsets(0, 0, 0, 0));
    panel->x = left_cursor;
    panel->y = 0;
    panel->width = panel->side_width;
    panel->height = panel_bottom;
    int px = left_cursor + panel->inset_left;
    int py = panel->inset_top;
    int pw = std::max(1, panel->side_width - panel->inset_left - panel->inset_right);
    int ph = std::max(1, panel_bottom - panel->inset_top - panel->inset_bottom);
    panel->widget->SetVisible(true);
    panel->widget->SetBounds(CefRect(px, py, pw, ph));
    ApplyViewDecorations(panel);
    z_order.push_back(panel->widget);
    left_cursor += panel->side_width;
  }

  int right_cursor = win_w;
  for (int panel_id : window->right_view_ids) {
    auto panel = FindView(panel_id);
    if (!panel || !panel->widget || panel->destroying)
      continue;
    if (panel->side_width <= 0) {
      RemoveWindowChild(panel->widget);
      panel->widget->SetVisible(false);
      panel->width = 0;
      continue;
    }
    int slot_x = right_cursor - panel->side_width;
    right_cursor = slot_x;
    EnsureWindowChild(window->window, panel->widget);
    panel->widget->SetFocusable(true);
    panel->widget->SetInsets(CefInsets(0, 0, 0, 0));
    panel->x = slot_x;
    panel->y = 0;
    panel->width = panel->side_width;
    panel->height = panel_bottom;
    int px = slot_x + panel->inset_left;
    int py = panel->inset_top;
    int pw = std::max(1, panel->side_width - panel->inset_left - panel->inset_right);
    int ph = std::max(1, panel_bottom - panel->inset_top - panel->inset_bottom);
    panel->widget->SetVisible(true);
    panel->widget->SetBounds(CefRect(px, py, pw, ph));
    ApplyViewDecorations(panel);
    z_order.push_back(panel->widget);
  }

#ifdef CL_CEF_HAS_VIEWPORT_CUTOUT
  if (window->frame_enabled) {
    if (!window->matte) {
      window->matte = CefPanel::CreatePanel(nullptr);
      window->matte->ClearLayout();
    }
    EnsureWindowChild(window->window, window->matte);
    window->matte->SetFocusable(false);
    window->matte->SetInsets(CefInsets(0, 0, 0, 0));
    window->matte->SetBounds(CefRect(0, 0, win_w, win_h));
    window->matte->SetVisible(true);
    int cut_x = left_cursor > 0 ? left_cursor : window->frame_left;
    int cut_y = window->frame_top;
    int cut_right = right_cursor < win_w ? right_cursor : (win_w - window->frame_right);
    int cut_bottom = bottom_cursor - window->frame_bottom;
    int cut_w = std::max(1, cut_right - cut_x);
    int cut_h = std::max(1, cut_bottom - cut_y);
    window->matte->SetViewportCutout(
        true, cut_x, cut_y, cut_w, cut_h,
        window->frame_radius, window->frame_blur,
        window->frame_tint_color, window->frame_border_color);
    auto insert_pos = (!z_order.empty() && window->page_view_id > 0)
                          ? (z_order.begin() + 1)
                          : z_order.begin();
    z_order.insert(insert_pos, window->matte);
  } else if (window->matte) {
    window->matte->SetViewportCutout(false, 0, 0, 0, 0, 0, 0, 0, 0);
    window->matte->SetVisible(false);
    CefRefPtr<CefView> parent = window->matte->GetParentView();
    if (parent && parent->IsSame(window->window)) {
      auto insert_pos = (!z_order.empty() && window->page_view_id > 0)
                            ? (z_order.begin() + 1)
                            : z_order.begin();
      z_order.insert(insert_pos, window->matte);
    }
  }
#endif

  for (int bar_id : window->bar_view_ids) {
    auto bar = FindView(bar_id);
    if (bar && bar->widget && !bar->destroying) {
      CefRefPtr<CefView> parent = bar->widget->GetParentView();
      if (parent && parent->IsSame(window->window))
        z_order.push_back(bar->widget);
    }
  }

  for (int idx = 0; idx < static_cast<int>(z_order.size()); ++idx) {
    if (idx < static_cast<int>(window->window->GetChildViewCount()) &&
        !window->window->GetChildViewAt(idx)->IsSame(z_order[static_cast<size_t>(idx)])) {
      window->window->ReorderChildView(z_order[static_cast<size_t>(idx)], idx);
    }
  }

  window->laying_out = false;
#else
  (void)window;
#endif
}

}
}

std::shared_ptr<WindowRecord> OwningWindow(const std::shared_ptr<ViewRecord>& record) {
  if (!record)
    return nullptr;
  if (record->window_id > 0) {
    if (auto win = FindWindow(record->window_id))
      return win;
  }
  if (record->widget)
    return FindWindowByWidget(record->widget->GetWindow());
  return nullptr;
}

void PlaceContentView(const std::shared_ptr<WindowRecord>& window,
                      const std::shared_ptr<ViewRecord>& view) {
  if (!window || !window->window || !view || !view->widget || view->destroying)
    return;
  view->window_id = window->id;
#ifdef CL_CEF_HAS_CLEAR_LAYOUT
  DetachFromWindowSlots(window, view->id);
  if (view->content_slot == 1)
    window->left_view_ids.push_back(view->id);
  else if (view->content_slot == 2)
    window->right_view_ids.push_back(view->id);
  else
    window->page_view_id = view->id;
  LayoutWindowViews(window);
  ApplyHostIdentity(window->window, window->instance);
#else
  EnsureContentRow(window);
  if (!window->content)
    return;
  bool side = view->content_slot == 1 || view->content_slot == 2;
  if (side && view->side_width <= 0) {
    if (CefRefPtr<CefView> parent = view->widget->GetParentView()) {
      if (auto panel = parent->AsPanel())
        panel->RemoveChildView(view->widget);
    }
    view->widget->SetVisible(false);
    window->content->InvalidateLayout();
    window->content->Layout();
    window->window->Layout();
    return;
  }
  view->widget->SetVisible(true);
  CefRefPtr<CefView> parent = view->widget->GetParentView();
  bool in_content = parent && window->content->IsSame(parent);
  if (parent && !in_content) {
    if (auto panel = parent->AsPanel())
      panel->RemoveChildView(view->widget);
    in_content = false;
  }
  if (!(in_content && OnRequestedSide(window, view))) {
    int index = ContentIndex(window, view, in_content);
    if (in_content)
      window->content->ReorderChildView(view->widget, index);
    else
      window->content->AddChildViewAt(view->widget, index);
  }
  if (window->content_layout)
    window->content_layout->SetFlexForView(view->widget, side ? 0 : 1);
  view->widget->SetFocusable(true);
  view->widget->InvalidateLayout();
  window->content->Layout();
  window->window->Layout();
  ApplyViewDecorations(view);
  ApplyHostIdentity(window->window, window->instance);
#endif
}

void PlaceView(const std::shared_ptr<WindowRecord>& window,
               const std::shared_ptr<ViewRecord>& view,
               int index) {
  if (!window || !window->window || !view || !view->widget || view->destroying)
    return;
  view->window_id = window->id;
#ifdef CL_CEF_HAS_CLEAR_LAYOUT
  DetachFromWindowSlots(window, view->id);
  if (view->bar) {
    if (index >= 1 && index - 1 <= static_cast<int>(window->bar_view_ids.size())) {
      window->bar_view_ids.insert(
          window->bar_view_ids.begin() + (index - 1), view->id);
    } else {
      window->bar_view_ids.push_back(view->id);
    }
  } else {
    window->page_view_id = view->id;
  }
  LayoutWindowViews(window);
  ApplyHostIdentity(window->window, window->instance);
#else
  // Remove + Add on a view that is already parented registers its widget
  // observer a second time. Chromium then aborts the UI thread.
  CefRefPtr<CefView> parent = view->widget->GetParentView();
  if (parent && !parent->IsSame(window->window)) {
    if (auto panel = parent->AsPanel())
      panel->RemoveChildView(view->widget);
    parent = view->widget->GetParentView();
  }
  bool inserted = false;
  if (!parent) {
    if (index < 0)
      window->window->AddChildView(view->widget);
    else
      window->window->AddChildViewAt(view->widget, index);
    inserted = true;
  } else if (index >= 0) {
    window->window->ReorderChildView(view->widget, index);
  }
  if (window->layout && (inserted || !view->flex_set)) {
    window->layout->SetFlexForView(view->widget, view->bar ? 0 : 1);
    view->flex_set = true;
  }
  view->widget->SetFocusable(true);
  window->window->Layout();
  ApplyViewDecorations(view);
  // Adding a browser view is when Chrome paints the product logo again.
  ApplyHostIdentity(window->window, window->instance);
#endif
}

void cl_cef_window_add_view(int window_id, int view_id) {
  auto window = FindWindow(window_id);
  auto view = FindView(view_id);
  CallUI([window, view]() { PlaceView(window, view, -1); });
}

void cl_cef_window_add_view_at(int window_id, int view_id, int index) {
  auto window = FindWindow(window_id);
  auto view = FindView(view_id);
  CallUI([window, view, index]() { PlaceView(window, view, index); });
}

void cl_cef_window_remove_view(int window_id, int view_id) {
  auto window = FindWindow(window_id);
  auto view = FindView(view_id);
  CallUI([window, view, view_id]() {
    if (window)
      DetachFromWindowSlots(window, view_id);
    if (!view || !view->widget)
      return;
    view->window_id = 0;
    if (CefRefPtr<CefView> parent = view->widget->GetParentView()) {
      if (auto panel = parent->AsPanel())
        panel->RemoveChildView(view->widget);
    }
    if (window)
      LayoutWindowViews(window);
  });
}

void cl_cef_window_add_content_view(int window_id, int view_id, int side) {
  auto window = FindWindow(window_id);
  auto view = FindView(view_id);
  if (view)
    view->content_slot = side;
  CallUI([window, view]() { PlaceContentView(window, view); });
}

void cl_cef_window_set_viewport_frame(int window_id,
                                      int enabled,
                                      int top,
                                      int left,
                                      int bottom,
                                      int right,
                                      int corner_radius,
                                      int blur_radius,
                                      unsigned int tint_color,
                                      unsigned int border_color) {
  auto window = FindWindow(window_id);
  if (!window)
    return;
  CallUI([window, enabled, top, left, bottom, right, corner_radius, blur_radius, tint_color, border_color]() {
    window->frame_enabled = enabled != 0;
    window->frame_top = std::max(0, top);
    window->frame_left = std::max(0, left);
    window->frame_bottom = std::max(0, bottom);
    window->frame_right = std::max(0, right);
    window->frame_radius = std::max(0, corner_radius);
    window->frame_blur = std::max(0, blur_radius);
    window->frame_tint_color = tint_color;
    window->frame_border_color = border_color;
    LayoutWindowViews(window);
  });
}

void cl_cef_view_set_side_width(int id, int width, int side) {
  auto record = FindView(id);
  if (!record)
    return;
  record->content_slot = side;
  record->side_width = width > 0 ? width : 0;
  record->width = record->side_width;
  CallUI([record]() {
    if (!record->widget)
      return;
    auto window = OwningWindow(record);
    if (window)
      PlaceContentView(window, record);
  });
}

void ViewContextHandler::Finish() {
  bool expected = false;
  if (!finished_.compare_exchange_strong(expected, true))
    return;
  try {
    done_->set_value();
  } catch (const std::future_error&) {
  }
}

std::vector<CefRefPtr<ViewContextHandler>> g_panel_waiters;

class PanelContextHandler : public CefRequestContextHandler {
 public:
  void OnRequestContextInitialized(CefRefPtr<CefRequestContext> context) override {
    g_panel_context = context;
    std::vector<CefRefPtr<ViewContextHandler>> waiters;
    waiters.swap(g_panel_waiters);
    for (const auto& waiter : waiters)
      waiter->OnRequestContextInitialized(context);
  }

 private:
  IMPLEMENT_REFCOUNTING(PanelContextHandler);
};

void WaitForPanelContext(CefRefPtr<ViewContextHandler> handler) {
  if (g_panel_context) {
    handler->OnRequestContextInitialized(g_panel_context);
    return;
  }
  g_panel_waiters.push_back(handler);
  if (g_panel_waiters.size() > 1)
    return;
  CefRequestContextSettings settings;
  if (!g_root_cache_path.empty())
    CefString(&settings.cache_path) = g_root_cache_path + "/panels";
  if (!CefRequestContext::CreateContext(settings, new PanelContextHandler())) {
    std::vector<CefRefPtr<ViewContextHandler>> waiters;
    waiters.swap(g_panel_waiters);
    for (const auto& waiter : waiters)
      waiter->Fail();
  }
}

void ViewContextHandler::OnRequestContextInitialized(CefRefPtr<CefRequestContext> context) {
  if (!record_->destroying && context) {
    record_->context = context;
    // The status, message, and prompt views use this context. Their buttons
    // fetch lisp: URLs, which only resolve where a factory is registered.
    RegisterSchemeFactories(context);
    CefBrowserSettings browser_settings;
    ConfigureBrowserBackground(browser_settings, record_->background_color, record_->transparent_background);
    record_->widget = CefBrowserView::CreateBrowserView(
        new Client(record_->id), url_, browser_settings, nullptr, context,
        new BrowserViewDelegate(style_, record_->id));
    PaintViewBackground(record_->widget, record_->background_color, record_->transparent_background);
    ApplyViewDecorations(record_);
  }
  Finish();
}

void cl_cef_set_background_color(unsigned int color) {
  g_background_color.store(NormalizeBackground(color));
}

int cl_cef_view_create(const char* url, int alloy, int isolated, unsigned int background_color) {
  int id = AllocateId();
  auto record = std::make_shared<ViewRecord>();
  record->id = id;
  record->isolated = isolated != 0;
  record->background_color = ResolveBackground(background_color);
  {
    std::lock_guard<std::mutex> lock(g_mu);
    g_views[id] = record;
  }
  std::string initial = url && *url ? url : "about:blank";
  cef_runtime_style_t style = alloy ? CEF_RUNTIME_STYLE_ALLOY : CEF_RUNTIME_STYLE_CHROME;
  if (record->isolated && !CefCurrentlyOn(TID_UI)) {
    auto done = std::make_shared<std::promise<void>>();
    auto ready = done->get_future();
    CefPostTask(TID_UI, new ClosureTask([record, initial, style, done]() {
                  WaitForPanelContext(new ViewContextHandler(record, initial, style, done));
                }));
    ready.wait_for(std::chrono::seconds(30));
  } else {
    CallUI([record, initial, style]() {
      CefRequestContextSettings context_settings;
      record->context = CefRequestContext::CreateContext(context_settings, nullptr);
      CefBrowserSettings browser_settings;
      ConfigureBrowserBackground(browser_settings, record->background_color, record->transparent_background);
      record->widget = CefBrowserView::CreateBrowserView(
          new Client(record->id), initial, browser_settings, nullptr,
          record->isolated ? record->context : nullptr,
          new BrowserViewDelegate(style, record->id));
      PaintViewBackground(record->widget, record->background_color, record->transparent_background);
      ApplyViewDecorations(record);
    });
  }
  if (!record->widget) {
    record->destroying = true;
    std::lock_guard<std::mutex> lock(g_mu);
    g_views.erase(id);
    return 0;
  }
  return id;
}

void cl_cef_view_destroy(int id) {
  auto record = FindView(id);
  if (!record)
    return;
  // CefRefPtrs have to be released on the UI thread. Releasing the browser
  // view here, before CloseBrowser has destroyed the browser, hits
  // ~CefViewView's CHECK. OnBrowserDestroyed drops the view once that is done.
  // A browser that is still being created is closed from OnAfterCreated.
  CallUI([record]() {
    if (record->destroying)
      return;
    record->destroying = true;
    record->pending.clear();
    if (record->devtools_observer)
      record->devtools_observer->CancelAll();
    auto owning_window = OwningWindow(record);
    if (owning_window)
      DetachFromWindowSlots(owning_window, record->id);
    record->window_id = 0;
    CefRefPtr<CefBrowser> browser = record->browser;
    if (!browser && record->widget)
      browser = record->widget->GetBrowser();
    if (record->widget) {
      if (CefRefPtr<CefView> parent = record->widget->GetParentView()) {
        if (auto panel = parent->AsPanel())
          panel->RemoveChildView(record->widget);
      }
    }
    if (owning_window)
      LayoutWindowViews(owning_window);
    if (browser) {
      record->close_started = true;
      record->browser = nullptr;
      record->widget = nullptr;
      DropView(record);
      return;
    }
    // Creation has not reported a browser yet. OnAfterCreated releases it.
    CefPostTask(TID_UI, new ClosureTask([record]() {
                  if (record->close_started)
                    return;
                  CefRefPtr<CefBrowser> late = record->browser;
                  if (!late && record->widget)
                    late = record->widget->GetBrowser();
                  if (!late) {
                    if (!record->widget)
                      DropView(record);
                    return;
                  }
                  record->close_started = true;
                  record->browser = nullptr;
                  record->widget = nullptr;
                  DropView(record);
                }));
  });
}

void cl_cef_view_set_background_color(int id, unsigned int color) {
  auto record = FindView(id);
  if (!record)
    return;
  if (color == 0) {
    record->transparent_background = true;
    record->background_color = 0;
  } else {
    record->transparent_background = false;
    record->background_color = ResolveBackground(color);
  }
  CallUI([record]() {
    PaintViewBackground(record->widget, record->background_color, record->transparent_background);
  });
}

unsigned int cl_cef_view_background_color(int id) {
  auto record = FindView(id);
  return record ? record->background_color : 0;
}

void cl_cef_view_set_insets(int id, int top, int left, int bottom, int right) {
  auto record = FindView(id);
  if (!record)
    return;
  int clamped_top = top > 0 ? top : 0;
  int clamped_left = left > 0 ? left : 0;
  int clamped_bottom = bottom > 0 ? bottom : 0;
  int clamped_right = right > 0 ? right : 0;
  CallUI([record, clamped_top, clamped_left, clamped_bottom, clamped_right]() {
    if (!record->widget)
      return;
    if (record->insets_applied &&
        record->inset_top == clamped_top &&
        record->inset_left == clamped_left &&
        record->inset_bottom == clamped_bottom &&
        record->inset_right == clamped_right)
      return;
    record->inset_top = clamped_top;
    record->inset_left = clamped_left;
    record->inset_bottom = clamped_bottom;
    record->inset_right = clamped_right;
    record->insets_applied = true;
#ifdef CL_CEF_HAS_CLEAR_LAYOUT
    if (auto win = OwningWindow(record))
      LayoutWindowViews(win);
#else
    CefRect before = record->widget->GetBounds();
    record->widget->SetInsets(
        CefInsets(clamped_top, clamped_left, clamped_bottom, clamped_right));
    record->widget->InvalidateLayout();
    if (auto window = record->widget->GetWindow())
      window->Layout();
    CefRect after = record->widget->GetBounds();
    if (after.width > 0 && after.height > 0 &&
        after.x == before.x && after.y == before.y &&
        after.width == before.width && after.height == before.height) {
      record->widget->SetSize(CefSize(after.width, after.height + 1));
      record->widget->SetBounds(after);
    }
    ApplyViewDecorations(record);
#endif
  });
}

void cl_cef_view_set_corner_radius(int id, int radius) {
  auto record = FindView(id);
  if (!record)
    return;
  int corner = radius > 0 ? radius : 0;
  CallUI([record, corner]() {
    record->corner_radius = corner;
    if (!record->widget)
      return;
#ifdef CL_CEF_HAS_CORNER_RADIUS
    record->widget->SetCornerRadius(corner);
#else
    (void)corner;
#endif
  });
}

void cl_cef_view_set_background_blur(int id, int radius) {
  auto record = FindView(id);
  if (!record)
    return;
  int blur = radius > 0 ? radius : 0;
  CallUI([record, blur]() {
    record->background_blur = blur;
    if (!record->widget)
      return;
#ifdef CL_CEF_HAS_BACKGROUND_BLUR
    record->widget->SetBackgroundBlur(blur);
#else
    (void)blur;
#endif
  });
}

void cl_cef_view_set_safe_area_insets(int id, int top, int left, int bottom, int right) {
  auto record = FindView(id);
  if (!record)
    return;
  int ct = top > 0 ? top : 0;
  int cl = left > 0 ? left : 0;
  int cb = bottom > 0 ? bottom : 0;
  int cr = right > 0 ? right : 0;
  CallUI([record, ct, cl, cb, cr]() {
    record->safe_top = ct;
    record->safe_left = cl;
    record->safe_bottom = cb;
    record->safe_right = cr;
    record->safe_area_applied = true;
    if (!record->widget)
      return;
#ifdef CL_CEF_HAS_SAFE_AREA_INSETS
    record->widget->SetSafeAreaInsets(ct, cl, cb, cr);
#else
    (void)ct;
    (void)cl;
    (void)cb;
    (void)cr;
#endif
  });
}

void cl_cef_view_set_bar_height(int id, int height) {
  auto record = FindView(id);
  if (!record)
    return;
  record->bar = true;
  record->bar_height = height > 0 ? height : 0;
  record->height = record->bar_height;
  CallUI([record]() {
    if (!record->widget)
      return;
#ifdef CL_CEF_HAS_CLEAR_LAYOUT
    if (auto win = OwningWindow(record))
      LayoutWindowViews(win);
    else
      record->widget->SetVisible(record->bar_height > 0);
#else
    record->widget->SetVisible(record->bar_height > 0);
    record->widget->InvalidateLayout();
    if (auto window = record->widget->GetWindow())
      window->Layout();
#endif
  });
}

void cl_cef_view_set_bounds(int id, int x, int y, int width, int height) {
  auto record = FindView(id);
  if (record) {
    record->x = x;
    record->y = y;
    record->width = width;
    record->height = height;
    if (record->bar)
      record->bar_height = height > 0 ? height : 0;
  }
  // CefView::GetBounds faults once the view is in a window. The box layout
  // owns child rectangles; SetBounds on a bar expands it back to the
  // browser's preferred size.
  CallUI([record, x, y, width, height]() {
    if (!record || !record->widget)
      return;
    if (record->bar)
      record->widget->SetVisible(height > 0);
#ifdef CL_CEF_HAS_CLEAR_LAYOUT
    if (auto owning = OwningWindow(record)) {
      LayoutWindowViews(owning);
      return;
    }
#endif
    if (auto window = record->widget->GetWindow()) {
      if (window->GetLayout()) {
        record->widget->InvalidateLayout();
        window->Layout();
        return;
      }
    }
    record->widget->SetBounds(CefRect(x, y, width, height));
  });
}

void cl_cef_view_get_bounds(int id, int* x, int* y, int* width, int* height) {
  auto record = FindView(id);
  if (x) *x = record ? record->x : 0;
  if (y) *y = record ? record->y : 0;
  if (width) *width = record ? record->width : 0;
  if (height) *height = record ? record->height : 0;
}

void cl_cef_view_focus(int id) {
  auto record = FindView(id);
  CallUI([record]() { FocusView(record); });
}

int cl_cef_view_is_focused(int id) {
  auto record = FindView(id);
  return CallUI([&]() { return record && record->focused ? 1 : 0; });
}

void cl_cef_view_load_url(int id, const char* url) {
  auto record = FindView(id);
  std::string target = url ? url : "";
  // WithBrowser may run the callback after this function returns, so the
  // callback owns its copy of the URL.
  CallUI([record, target]() {
    WithBrowser(record, [target](CefRefPtr<CefBrowser> browser) {
      if (browser && browser->GetMainFrame())
        browser->GetMainFrame()->LoadURL(target);
    });
  });
}

void cl_cef_view_load_html(int id, const char* html) {
  auto record = FindView(id);
  std::string target = std::string("data:text/html;base64,") + Base64(html ? html : "");
  CallUI([record, target]() {
    WithBrowser(record, [target](CefRefPtr<CefBrowser> browser) {
      if (browser && browser->GetMainFrame())
        browser->GetMainFrame()->LoadURL(target);
    });
  });
}

char* cl_cef_view_get_url(int id) {
  auto record = FindView(id);
  std::string url = CallUI([&]() {
    if (record && record->browser && record->browser->GetMainFrame())
      return record->browser->GetMainFrame()->GetURL().ToString();
    return std::string();
  });
  return Dup(url);
}

char* cl_cef_view_get_title(int id) {
  auto record = FindView(id);
  std::string title = CallUI([&]() {
    return record ? record->title : std::string();
  });
  return Dup(title);
}

void cl_cef_view_reload(int id) {
  auto record = FindView(id);
  CallUI([&]() {
    if (record && record->browser)
      record->browser->Reload();
  });
}

void cl_cef_view_stop(int id) {
  auto record = FindView(id);
  CallUI([&]() {
    if (record && record->browser)
      record->browser->StopLoad();
  });
}

void cl_cef_view_go_back(int id) {
  auto record = FindView(id);
  CallUI([&]() {
    if (record && record->browser && record->browser->CanGoBack())
      record->browser->GetMainFrame()->ExecuteJavaScript("history.back()", "", 0);
  });
}

void cl_cef_view_go_forward(int id) {
  auto record = FindView(id);
  CallUI([&]() {
    if (record && record->browser && record->browser->CanGoForward())
      record->browser->GetMainFrame()->ExecuteJavaScript("history.forward()", "", 0);
  });
}

int cl_cef_view_can_go_back(int id) {
  auto record = FindView(id);
  return CallUI([&]() { return record && record->browser && record->browser->CanGoBack() ? 1 : 0; });
}

int cl_cef_view_can_go_forward(int id) {
  auto record = FindView(id);
  return CallUI(
      [&]() { return record && record->browser && record->browser->CanGoForward() ? 1 : 0; });
}

void cl_cef_view_set_zoom_factor(int id, double factor) {
  auto record = FindView(id);
  CallUI([&]() {
    if (record && record->browser && factor >= 0.0)
      record->browser->GetHost()->SetZoomLevel(FactorToLevel(factor));
  });
}

double cl_cef_view_get_zoom_factor(int id) {
  auto record = FindView(id);
  return CallUI([&]() {
    if (!record || !record->browser)
      return 1.0;
    return LevelToFactor(record->browser->GetHost()->GetZoomLevel());
  });
}

void cl_cef_view_set_audio_muted(int id, int muted) {
  auto record = FindView(id);
  CallUI([&]() {
    if (!record)
      return;
    record->muted = muted != 0;
    if (record->browser)
      record->browser->GetHost()->SetAudioMuted(record->muted);
  });
}

int cl_cef_view_is_audio_muted(int id) {
  auto record = FindView(id);
  return CallUI([&]() {
    if (!record)
      return 0;
    if (record->browser)
      record->muted = record->browser->GetHost()->IsAudioMuted();
    return record->muted ? 1 : 0;
  });
}

void cl_cef_view_show_devtools(int id) {
  auto record = FindView(id);
  CallUI([&]() {
    if (!record || !record->browser)
      return;
    CefWindowInfo info;
    CefBrowserSettings settings;
    record->browser->GetHost()->ShowDevTools(info, nullptr, settings, CefPoint());
  });
}

void cl_cef_view_close_devtools(int id) {
  auto record = FindView(id);
  CallUI([&]() {
    if (record && record->browser)
      record->browser->GetHost()->CloseDevTools();
  });
}

void Edit(int id, void (CefFrame::*method)()) {
  auto record = FindView(id);
  CallUI([&]() {
    if (record && record->browser && record->browser->GetFocusedFrame())
      (record->browser->GetFocusedFrame().get()->*method)();
  });
}

void cl_cef_view_undo(int id) { Edit(id, &CefFrame::Undo); }
void cl_cef_view_redo(int id) { Edit(id, &CefFrame::Redo); }
void cl_cef_view_cut(int id) { Edit(id, &CefFrame::Cut); }
void cl_cef_view_copy(int id) { Edit(id, &CefFrame::Copy); }
void cl_cef_view_paste(int id) { Edit(id, &CefFrame::Paste); }
void cl_cef_view_select_all(int id) { Edit(id, &CefFrame::SelectAll); }

void cl_cef_view_insert_text(int id, const char* text) {
  auto record = FindView(id);
  std::string script = "document.execCommand('insertText', false, " + JsonString(text ? text : "") + ");";
  CallUI([record, script]() {
    WithBrowser(record, [script](CefRefPtr<CefBrowser> browser) {
      if (browser && browser->GetFocusedFrame())
        browser->GetFocusedFrame()->ExecuteJavaScript(script, "", 0);
    });
  });
}

int cl_cef_view_post_bytes(int id, const char* name, const void* bytes, size_t size) {
  if (!name || !name[0] || !bytes || size == 0)
    return 0;
  auto record = FindView(id);
  if (!record)
    return 0;
  std::string channel(name);
  auto payload = std::make_shared<std::vector<uint8_t>>(
      static_cast<const uint8_t*>(bytes), static_cast<const uint8_t*>(bytes) + size);
  return CallUI([record, channel, payload]() {
    if (!record->browser)
      return 0;
    CefRefPtr<CefFrame> frame = record->browser->GetMainFrame();
    if (!frame)
      return 0;
    CefRefPtr<CefSharedProcessMessageBuilder> builder =
        CefSharedProcessMessageBuilder::Create("cl-cef-bytes:" + channel, payload->size());
    if (!builder || !builder->IsValid() || !builder->Memory())
      return 0;
    std::memcpy(builder->Memory(), payload->data(), payload->size());
    CefRefPtr<CefProcessMessage> message = builder->Build();
    if (!message)
      return 0;
    frame->SendProcessMessage(PID_RENDERER, message);
    return 1;
  });
}

void cl_cef_view_execute_javascript(int id, const char* code) {
  auto record = FindView(id);
  std::string script = code ? code : "";
  CallUI([record, script]() {
    WithBrowser(record, [script](CefRefPtr<CefBrowser> browser) {
      if (browser && browser->GetMainFrame())
        browser->GetMainFrame()->ExecuteJavaScript(script, "", 0);
    });
  });
}

void cl_cef_view_execute_focused_javascript(int id, const char* code) {
  auto record = FindView(id);
  std::string script = code ? code : "";
  CallUI([record, script]() {
    if (record && record->browser) {
      auto frame = record->browser->GetFocusedFrame();
      if (frame)
        frame->ExecuteJavaScript(script, frame->GetURL(), 0);
    }
  });
}

void cl_cef_view_send_vertical_arrow(int id, int down) {
  auto record = FindView(id);
  CallUI([record, down]() {
    if (!record || !record->browser)
      return;
    auto host = record->browser->GetHost();
    auto params = CefDictionaryValue::Create();
    const char* key = down ? "ArrowDown" : "ArrowUp";
    params->SetString("key", key);
    params->SetString("code", key);
    params->SetInt("windowsVirtualKeyCode", down ? 40 : 38);
    for (const char* type : {"rawKeyDown", "keyUp"}) {
      params->SetString("type", type);
      host->ExecuteDevToolsMethod(++record->devtools_message_id, "Input.dispatchKeyEvent", params);
    }
  });
}

void cl_cef_view_edit_or_arrow(int id, const char* script, int down) {
  auto view = FindView(id);
  CallUI([view, code = std::string(script), down]() {
    auto frame = view && view->browser ? view->browser->GetFocusedFrame() : nullptr;
    if (!frame)
      return;
    auto message = CefProcessMessage::Create("cl-cef-edit-or-arrow");
    message->GetArgumentList()->SetString(0, code);
    message->GetArgumentList()->SetBool(1, down != 0);
    frame->SendProcessMessage(PID_RENDERER, message);
  });
}

char* cl_cef_view_execute_javascript_sync(int id, const char* code, int* success) {
  if (success)
    *success = 0;
  if (CefCurrentlyOn(TID_UI))
    return nullptr;
  auto record = FindView(id);
  if (!record)
    return nullptr;
  auto waiter = std::make_shared<JsWaiter>();
  CefRefPtr<DevToolsObserver> observer;
  int message_id = CallUI([&]() {
    if (record->destroying || !record->browser)
      return 0;
    CefRefPtr<CefBrowserHost> host = record->browser->GetHost();
    if (!record->devtools_observer) {
      record->devtools_observer = new DevToolsObserver();
      record->devtools_registration = host->AddDevToolsMessageObserver(record->devtools_observer);
    }
    observer = record->devtools_observer;
    CefRefPtr<CefDictionaryValue> params = CefDictionaryValue::Create();
    params->SetString("expression", code ? code : "");
    params->SetBool("returnByValue", true);
    params->SetBool("awaitPromise", true);
    int assigned = ++record->devtools_message_id;
    observer->Expect(assigned, waiter);
    host->ExecuteDevToolsMethod(assigned, "Runtime.evaluate", params);
    return assigned;
  });
  if (message_id <= 0)
    return nullptr;
  bool completed = false;
  {
    std::unique_lock<std::mutex> lock(waiter->mu);
    completed = waiter->cv.wait_for(lock, std::chrono::seconds(30), [&]() { return waiter->done; });
  }
  if (!completed && observer)
    observer->Cancel(message_id);
  if (success)
    *success = waiter->success ? 1 : 0;
  return waiter->success ? Dup(waiter->json) : nullptr;
}

char* cl_cef_view_insert_css(int id, const char* css) {
  auto record = FindView(id);
  if (!record || !css)
    return nullptr;
  std::string key = CallUI([record, css = std::string(css)]() {
    std::string identifier = "cl-cef-css-" + std::to_string(record->next_css_id++);
    record->css[identifier] = css;
    WithBrowser(record, [identifier, css](CefRefPtr<CefBrowser> browser) {
      if (browser)
        ApplyCss(browser->GetMainFrame(), identifier, css);
    });
    return identifier;
  });
  return Dup(key);
}

void cl_cef_view_remove_inserted_css(int id, const char* key) {
  auto record = FindView(id);
  if (!record || !key)
    return;
  std::string identifier(key);
  CallUI([record, identifier]() {
    record->css.erase(identifier);
    std::string script =
        "(()=>{var node=document.getElementById(" + JsonString(identifier) +
        ");if(node)node.remove();})()";
    WithBrowser(record, [script](CefRefPtr<CefBrowser> browser) {
      if (browser && browser->GetMainFrame())
        browser->GetMainFrame()->ExecuteJavaScript(script, "", 0);
    });
  });
}

int cl_cef_view_add_user_script(int id, const char* code, int document_start, int all_frames) {
  auto record = FindView(id);
  if (!record || !code)
    return 0;
  return CallUI([&]() {
    UserScript script;
    script.id = record->next_script_id++;
    script.code = code;
    script.at_start = document_start != 0;
    script.all_frames = all_frames != 0;
    record->scripts.push_back(script);
    if (!script.at_start) {
      WithBrowser(record, [code = script.code](CefRefPtr<CefBrowser> browser) {
        if (browser && browser->GetMainFrame())
          browser->GetMainFrame()->ExecuteJavaScript(code, "", 0);
      });
    }
    return script.id;
  });
}

void cl_cef_view_remove_user_script(int id, int script_id) {
  auto record = FindView(id);
  CallUI([&]() {
    if (!record)
      return;
    auto& scripts = record->scripts;
    scripts.erase(std::remove_if(scripts.begin(), scripts.end(),
                                 [&](const UserScript& script) { return script.id == script_id; }),
                  scripts.end());
  });
}

void cl_cef_view_download_url(int id, const char* url) {
  auto record = FindView(id);
  std::string target = url ? url : "";
  CallUI([&]() {
    WithBrowser(record, [&](CefRefPtr<CefBrowser> browser) {
      browser->GetHost()->StartDownload(target);
    });
  });
}

void cl_cef_view_set_blocked_hosts(int id, const char* hosts) {
  auto record = FindView(id);
  if (!record)
    return;
  record->blocked_hosts.store(ParseBlockedHosts(hosts));
}

void cl_cef_view_set_images_enabled(int id, int enabled) {
  auto record = FindView(id);
  if (record)
    record->images.store(enabled != 0);
}

int cl_cef_view_images_enabled(int id) {
  auto record = FindView(id);
  return record && record->images.load() ? 1 : 0;
}

void cl_cef_view_set_user_agent(int id, const char* user_agent) {
  auto record = FindView(id);
  std::string agent = user_agent ? user_agent : "";
  CallUI([&]() {
    if (!record)
      return;
    record->user_agent = agent;
    WithBrowser(record, [&](CefRefPtr<CefBrowser> browser) {
      CefRefPtr<CefDictionaryValue> params = CefDictionaryValue::Create();
      params->SetString("userAgent", agent);
      browser->GetHost()->ExecuteDevToolsMethod(0, "Network.setUserAgentOverride", params);
    });
  });
}

char* cl_cef_view_get_user_agent(int id) {
  auto record = FindView(id);
  std::string agent = CallUI([&]() { return record ? record->user_agent : std::string(); });
  return Dup(agent);
}

void cl_cef_view_set_proxy(int id, const char* proxy_server, const char* bypass_list) {
  auto record = FindView(id);
  std::string server = proxy_server ? proxy_server : "";
  std::string bypass = bypass_list ? bypass_list : "";
  CallUI([&]() {
    if (!record)
      return;
    record->proxy = server;
    SetProxyPreference(record->context, server, bypass);
  });
}

char* cl_cef_view_get_proxy(int id) {
  auto record = FindView(id);
  std::string proxy = CallUI([&]() { return record ? record->proxy : std::string(); });
  return Dup(proxy);
}

void cl_cef_view_set_cookie_policy(int id, int policy) {
  auto record = FindView(id);
  CallUI([&]() {
    if (!record)
      return;
    record->cookie_policy = policy;
    SetCookiePreference(record->context, policy);
  });
}

int cl_cef_view_cookie_policy(int id) {
  auto record = FindView(id);
  return CallUI([&]() { return record ? record->cookie_policy : 0; });
}

void cl_cef_download_cancel(unsigned int download_id) {
  CallUI([&]() {
    auto found = g_download_callbacks.find(download_id);
    if (found != g_download_callbacks.end() && found->second)
      found->second->Cancel();
  });
}

void cl_cef_menu_add_separator(void) {
  if (CefCurrentlyOn(TID_UI) && g_menu)
    g_menu->AddSeparator();
}

void cl_cef_menu_add_item(int command_id, const char* label) {
  if (CefCurrentlyOn(TID_UI) && g_menu && label)
    g_menu->AddItem(command_id, label);
}

}  // extern "C"
