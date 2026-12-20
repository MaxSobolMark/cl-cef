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
 * The script itself is Parenscript. The browser process writes it beside the
 * scheme list as cl-cef-input-script. This process only reads that file.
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
#include <fstream>
#include <sstream>
#include <string>

#if defined(__linux__)
#include <csignal>
#include <sys/prctl.h>
#include <unistd.h>
#endif

#if defined(__APPLE__)
#include "include/cef_sandbox_mac.h"
#include "include/wrapper/cef_library_loader.h"
#endif

namespace {

std::string& InputScript() {
  static std::string script;
  return script;
}

void LoadInputScript(int argc, char** argv) {
  std::string directory = cl_cef_switch_value(argc, argv, "user-data-dir");
  if (directory.empty())
    return;
  std::ifstream in(directory + "/cl-cef-input-script");
  if (!in)
    return;
  std::ostringstream out;
  out << in.rdbuf();
  InputScript() = out.str();
}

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
    if (frame && !InputScript().empty())
      frame->ExecuteJavaScript(InputScript(), frame->GetURL(), 0);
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
  /* Read the scheme list and input script before the sandbox is entered: they
   * live in the user data directory, which sandboxed processes cannot read. */
  cl_cef_note_schemes_from_argv(argc, argv);
  cl_cef_note_schemes_from_user_data(argc, argv);
  LoadInputScript(argc, argv);
#if defined(__APPLE__)
  /* Enter the macOS sandbox before the CEF framework is loaded, as CEF
   * requires. When the browser process runs with the sandbox disabled, this
   * returns success without restricting the process. The framework is loaded
   * at runtime (the helper does not link it), from
   * ../../../Chromium Embedded Framework.framework relative to the helper. */
  CefScopedSandboxContext sandbox_context;
  if (!sandbox_context.Initialize(argc, argv))
    return 1;
  CefScopedLibraryLoader library_loader;
  if (!library_loader.LoadInHelper())
    return 1;
#endif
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
