/*
 * SPDX-FileCopyrightText: Atlas Engineer LLC
 * SPDX-License-Identifier: BSD-3-Clause
 *
 * CEF subprocess. The browser process points browser_subprocess_path here.
 * Custom schemes are read from CL_CEF_SCHEMES, which the parent publishes
 * before CefInitialize. The render-process side of CefMessageRouter installs
 * window.cefQuery so page scripts can report input to the browser process.
 * A scroll listener uses that same channel. It is not a network fetch, so a
 * page Content-Security-Policy cannot block it and does not have to be bypassed.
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
  if (window !== window.top) return;
  var scrolling = false, scrollTimer = 0, scheduled = false, last = -1;
  var dirty = false, quietTimer = 0, seen = false, lastH = 0, lastW = 0, lastN = -1, lastImg = 0;
  var imageLoads = 0;
  function fingerprint() {
    var el = document.scrollingElement || document.documentElement;
    var imgs = document.images, n = 0, i;
    for (i = 0; i < imgs.length; i++) if (imgs[i].complete && imgs[i].naturalWidth) n++;
    return [(el && el.scrollHeight) || 1, (el && el.scrollWidth) || 1, n, imageLoads];
  }
  function remember(fp) {
    seen = true;
    lastH = fp[0];
    lastW = fp[1];
    lastN = fp[2];
    lastImg = fp[3];
  }
  function changed(fp) {
    return !seen || fp[0] !== lastH || fp[1] !== lastW || fp[2] !== lastN || fp[3] !== lastImg;
  }
  function settle() {
    if (scrolling || !dirty) return;
    dirty = false;
    var fp = fingerprint();
    if (!changed(fp)) return;
    remember(fp);
    send({kind: "page-settled"});
  }
  function arm(reset) {
    if (quietTimer) {
      if (!reset) return;
      clearTimeout(quietTimer);
      quietTimer = 0;
    }
    quietTimer = setTimeout(function () {
      quietTimer = 0;
      if (scrolling) { arm(false); return; }
      settle();
    }, 500);
  }
  function poke(reset) { dirty = true; arm(reset); }
  function onScroll() {
    scrolling = true;
    if (scrollTimer) clearTimeout(scrollTimer);
    scrollTimer = setTimeout(function () {
      scrolling = false;
      scrollTimer = 0;
      dirty = true;
      if (quietTimer) { clearTimeout(quietTimer); quietTimer = 0; }
      settle();
    }, 500);
    if (scheduled) return;
    scheduled = true;
    requestAnimationFrame(function () {
      scheduled = false;
      var el = document.scrollingElement || document.documentElement;
      var h = (el && el.scrollHeight) || 1;
      var bucket = Math.round((window.scrollY || 0) / h * 400);
      if (bucket === last) return;
      last = bucket;
      send({kind: "page-scroll"});
    });
  }
  function onImage(event) {
    var target = event.target;
    if (target && target.localName === "img") poke(true);
  }
  function noteImageEntries(entries) {
    var added = 0, i, kind;
    for (i = 0; i < entries.length; i++) {
      kind = entries[i].initiatorType;
      /* img elements inside a shadow root never reach document.images or a
       * window load listener. YouTube paints its thumbnails that way. */
      if (kind === "img" || kind === "image") added++;
    }
    if (!added) return;
    imageLoads += added;
    poke(true);
  }
  window.addEventListener("scroll", onScroll, true);
  window.addEventListener("load", onImage, true);
  if (window.MutationObserver && document.documentElement) {
    var observer = new MutationObserver(function () { poke(false); });
    observer.observe(document.documentElement, {childList: true, subtree: true});
  }
  if (window.PerformanceObserver) {
    try {
      var resources = new PerformanceObserver(function (list) { noteImageEntries(list.getEntries()); });
      resources.observe({type: "resource", buffered: true});
    } catch (e) {}
  }
  /* Layout can grow after the nodes we can see are already in place. */
  setInterval(function () {
    if (scrolling) return;
    if (changed(fingerprint())) poke(false);
  }, 500);
  window.__clCefPage = {get scrolling() { return scrolling; }};
  poke(true);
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
