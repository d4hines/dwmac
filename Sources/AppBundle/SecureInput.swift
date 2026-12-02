import AppKit
import Carbon
import Common

// While an app holds macOS Secure Input (a focused password field, usually), key presses don't reach the event tap,
// so no binding works. Nothing can take it away from the app. dwmac says who holds it in the menu bar, and Lean
// focuses that app's window once, when it takes hold (`State.secureInput` in Lean/DwmacCore/Model.lean)

/// The pid of the app holding Secure Input, or 0 if macOS doesn't say which
private func secureInputPid() -> pid_t? {
    guard IsSecureEventInputEnabled() else { return nil }
    let session = CGSessionCopyCurrentDictionary() as? [String: Any]
    return (session?["kCGSSessionSecureInputPID"] as? NSNumber)?.int32Value ?? 0
}

@MainActor private var lastPolledPid: pid_t? = nil

/// Tell Lean who holds Secure Input, and name it in the menu bar
@MainActor func syncSecureInput() {
    let pid = secureInputPid()
    lastPolledPid = pid
    let app = pid.flatMap { NSRunningApplication(processIdentifier: $0) }
    leanApply(.secureInput(pid.map { app?.bundleIdentifier ?? "pid:\($0)" }))
    TrayMenuModel.shared.secureInputHolder = pid.map { app?.localizedName ?? app?.bundleIdentifier ?? "pid \($0)" }
}

/// macOS doesn't announce Secure Input changes, so look once a second
@MainActor func initSecureInputWatch() {
    Timer.scheduledTimer(withTimeInterval: 1, repeats: true) { _ in
        Task { @MainActor in
            if secureInputPid() != lastPolledPid && TrayMenuModel.shared.isEnabled {
                scheduleRefreshSession(.globalObserver("secureInput"))
            }
        }
    }
}
