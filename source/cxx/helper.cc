/*
 * SPDX-FileCopyrightText: Atlas Engineer LLC
 * SPDX-License-Identifier: BSD-3-Clause
 *
 * CEF subprocess. The browser process points browser_subprocess_path here.
 * Custom schemes are read from CL_CEF_SCHEMES, which the parent publishes
 * before CefInitialize. The render-process side of CefMessageRouter installs
 * window.cefQuery so page scripts can report input to the browser process.
 */

#include "schemes.hh"

#include "include/cef_app.h"
#include "include/cef_process_message.h"
#include "include/cef_render_process_handler.h"
#include "include/cef_shared_memory_region.h"
#include "include/cef_v8.h"
#include "include/wrapper/cef_message_router.h"

#include <cstdio>
#include <cstdlib>
#include <string>

#if defined(__linux__)
#include <csignal>
#include <sys/prctl.h>
#include <unistd.h>
#endif

namespace {

const char kInputScript[] = R"JS(
(function () {
  if (window.__clCefInput) return;
  window.__clCefInput = true;
  function send(payload) {
    if (!window.cefQuery) return;
    window.cefQuery({
      request: JSON.stringify(payload),
      persistent: false,
      onSuccess: function () {},
      onFailure: function () {}
    });
  }
  let lastFocus;
  /** Report transitions only, so caret movement sends no additional messages. */
  function reportFocus(control, editable) {
    if (control === lastFocus?.control && editable === lastFocus?.editable) return;
    lastFocus = {kind: "input-focus", control, editable};
    send(lastFocus);
  }
  const editingAttributes = new MutationObserver(trackFocus);
  /** Follow focus inside each open shadow root and watch inherited editability. */
  function trackFocus() {
    let element = document.activeElement;
    while (element?.shadowRoot) {
      const root = element.shadowRoot;
      root.addEventListener("focus", trackFocus, true);
      root.addEventListener("blur", trackFocus, true);
      if (!root.activeElement) break;
      element = root.activeElement;
    }
    editingAttributes.disconnect();
    for (let node = element; node; node = node.parentElement) {
      editingAttributes.observe(node, {attributes: true, attributeFilter: ["contenteditable"]});
    }
    reportFocus(!!element?.matches(":focus"), !!element?.isContentEditable);
  }
  /** Clear the frame's report when its document leaves the page. */
  function clearFocus() {
    editingAttributes.disconnect();
    reportFocus(false, false);
  }
  window.addEventListener("focus", trackFocus, true);
  window.addEventListener("blur", trackFocus, true);
  window.addEventListener("pageshow", trackFocus);
  window.addEventListener("pagehide", clearFocus);
  trackFocus();
  document.addEventListener("mousedown", function (event) {
    send({
      kind: "button",
      button: event.button,
      shift: !!event.shiftKey,
      control: !!event.ctrlKey,
      alt: !!event.altKey,
      meta: !!event.metaKey
    });
  }, true);
  document.addEventListener("wheel", function (event) {
    send({
      kind: "wheel",
      dx: event.deltaX,
      dy: event.deltaY,
      shift: !!event.shiftKey,
      control: !!event.ctrlKey,
      alt: !!event.altKey,
      meta: !!event.metaKey
    });
  }, true);
  document.addEventListener("mouseover", function (event) {
    var node = event.target;
    var href = "";
    while (node) {
      if (node.href) { href = node.href; break; }
      node = node.parentElement;
    }
    if (href) send({kind: "hover", url: href});
  }, true);
})();
)JS";

bool DeliverSharedBytes(CefRefPtr<CefFrame> frame, CefRefPtr<CefProcessMessage> message) {
  const std::string prefix = "cl-cef-bytes:";
  std::string name = message->GetName().ToString();
  if (name.compare(0, prefix.size(), prefix) != 0)
    return false;
  /* The mapping dies when this callback returns. Copy into an ArrayBuffer the
   * page can keep. CreateArrayBuffer (no copy) is null when the V8 sandbox is on. */
  CefRefPtr<CefSharedMemoryRegion> region = message->GetSharedMemoryRegion();
  if (!region || !region->IsValid() || !region->Memory() || !frame)
    return true;
  CefRefPtr<CefV8Context> context = frame->GetV8Context();
  if (!context || !context->Enter())
    return true;
  CefRefPtr<CefV8Value> global = context->GetGlobal();
  CefRefPtr<CefV8Value> receiver = global ? global->GetValue("clCefBytes") : nullptr;
  if (receiver && receiver->IsFunction()) {
    CefRefPtr<CefV8Value> bytes =
        CefV8Value::CreateArrayBufferWithCopy(region->Memory(), region->Size());
    if (bytes) {
      CefV8ValueList args;
      args.push_back(CefV8Value::CreateString(name.substr(prefix.size())));
      args.push_back(bytes);
      receiver->ExecuteFunctionWithContext(context, global, args);
    }
  }
  context->Exit();
  return true;
}

class HelperApp : public CefApp, public CefRenderProcessHandler {
 public:
  void OnRegisterCustomSchemes(CefRawPtr<CefSchemeRegistrar> registrar) override {
    cl_cef_register_schemes(registrar);
  }

  CefRefPtr<CefRenderProcessHandler> GetRenderProcessHandler() override { return this; }

  void OnWebKitInitialized() override {
    router_ = CefMessageRouterRendererSide::Create(CefMessageRouterConfig());
  }

  void OnContextCreated(CefRefPtr<CefBrowser> browser,
                        CefRefPtr<CefFrame> frame,
                        CefRefPtr<CefV8Context> context) override {
    if (router_)
      router_->OnContextCreated(browser, frame, context);
    if (frame)
      frame->ExecuteJavaScript(kInputScript, frame->GetURL(), 0);
  }

  void OnContextReleased(CefRefPtr<CefBrowser> browser,
                         CefRefPtr<CefFrame> frame,
                         CefRefPtr<CefV8Context> context) override {
    if (router_)
      router_->OnContextReleased(browser, frame, context);
  }

  bool OnProcessMessageReceived(CefRefPtr<CefBrowser> browser,
                                CefRefPtr<CefFrame> frame,
                                CefProcessId source_process,
                                CefRefPtr<CefProcessMessage> message) override {
    if (source_process == PID_BROWSER && message->GetName() == "cl-cef-edit-or-arrow") {
      auto context = frame->GetV8Context();
      auto args = message->GetArgumentList();
      CefRefPtr<CefV8Value> result;
      CefRefPtr<CefV8Exception> error;
      if (context && frame->IsFocused() &&
          context->Eval(args->GetString(0), frame->GetURL(), 0, result, error) &&
          result && result->IsBool() && !result->GetBoolValue()) {
        auto reply = CefProcessMessage::Create("cl-cef-unhandled-arrow");
        reply->GetArgumentList()->SetBool(0, args->GetBool(1));
        frame->SendProcessMessage(PID_BROWSER, reply);
      }
      return true;
    }
    if (DeliverSharedBytes(frame, message))
      return true;
    return router_ && router_->OnProcessMessageReceived(browser, frame, source_process, message);
  }

 private:
  CefRefPtr<CefMessageRouterRendererSide> router_;
  IMPLEMENT_REFCOUNTING(HelperApp);
};

}  // namespace

#if defined(__clang__)
__attribute__((no_stack_protector))
#elif defined(__GNUC__)
__attribute__((optimize("no-stack-protector")))
#endif
int main(int argc, char* argv[]) {
#if defined(__linux__)
  /* The zygote leaves Nyxt's process group, so the signal that kills Nyxt is
   * not delivered here. SIGKILL cannot be caught: Chromium handles SIGTERM and
   * would keep running after the parent died. */
  if (prctl(PR_SET_PDEATHSIG, SIGKILL) == 0 && getppid() == 1)
    _exit(0);
#endif
  cl_cef_note_schemes_from_argv(argc, argv);
  cl_cef_note_schemes_from_user_data(argc, argv);
  CefMainArgs main_args(argc, argv);
  CefRefPtr<HelperApp> app = new HelperApp();
  int code = CefExecuteProcess(main_args, app, nullptr);
  app = nullptr;
#if defined(__linux__)
  std::fflush(nullptr);
  _exit(code >= 0 ? code : 1);
#else
  if (code >= 0)
    return code;
  /* Launched as a browser process by mistake. */
  return 1;
#endif
}
