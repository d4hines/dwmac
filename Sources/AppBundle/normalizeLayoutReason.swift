import AppKit

/// Follow macOS: windows it took off the layout (native fullscreen, a hidden app, a background native tab) are parked
/// in Lean, minimized ones leave Lean until they're unminimized, and popups that turn out to be windows join it.
/// `nativeFocused` is never parked for not being drawn: a new window may not be on screen yet
@MainActor
func normalizeLayoutReason(nativeFocused: Window?) async throws {
    let drawn = onScreenWindowIds()
    for window in Window.allWindowsMap.values.sorted(by: { $0.windowId < $1.windowId }) {
        switch window.unmanaged {
            case .popup?:
                try await validateStillPopup(window)
            case .minimized(let wasFloating)?:
                if try await !window.isMacosMinimized {
                    window.manage(on: focus.workspace, floating: wasFloating)
                }
            case nil:
                guard window.lean != nil else { continue }
                let isMacosFullscreen = try await window.isMacosFullscreen
                let isMacosMinimized = try await (!isMacosFullscreen).andAsync { @MainActor @Sendable in try await window.isMacosMinimized }
                if isMacosMinimized {
                    window.unmanage(as: .minimized(wasFloating: window.isFloating))
                    continue
                }
                let isMacosWindowOfHiddenApp = !isMacosFullscreen &&
                    !config.automaticallyUnhideMacosHiddenApps && window.macAppUnsafe.nsApp.isHidden
                // A background tab (Finder's, Terminal's) is a window to AX, but macOS only draws the tab in front.
                // Tiling it would leave a hole, and moving it moves the tab in front
                let isUndrawn = !isMacosFullscreen && !isMacosWindowOfHiddenApp &&
                    drawn.map { !$0.contains(window.windowId) } == true && window.windowId != nativeFocused?.windowId
                let parked = isMacosFullscreen || isMacosWindowOfHiddenApp || isUndrawn
                if parked != window.isParked {
                    leanApply(.setParked(window.windowId, parked))
                }
        }
    }
}

/// The windows the WindowServer draws (dwmac's corner-hidden ones included: they're only off screen), `nil` if it
/// can't say. One lookup, no AX calls
@MainActor
private func onScreenWindowIds() -> Set<UInt32>? {
    guard let info = CGWindowListCopyWindowInfo(.optionOnScreenOnly, kCGNullWindowID) as? [[String: Any]] else { return nil }
    return Set(info.compactMap { $0[kCGWindowNumber as String] as? UInt32 })
}

/// Whether the WindowServer draws the window (see `onScreenWindowIds`)
@MainActor
func isDrawnByWindowServer(_ windowId: UInt32) -> Bool {
    guard let info = CGWindowListCopyWindowInfo(.optionIncludingWindow, CGWindowID(windowId)) as? [[String: Any]],
          let window = info.first
    else { return false }
    return (window[kCGWindowIsOnscreen as String] as? Bool) ?? false
}

@MainActor
private func validateStillPopup(_ window: Window) async throws {
    guard let window = window as? MacWindow else { return }
    let windowLevel = getWindowLevel(for: window.windowId)
    guard let type = try await window.windowKind(windowLevel)?.type else { return }
    if type != .popup {
        window.manage(on: focus.workspace, floating: type == .dialog)
        try await tryOnWindowDetected(window)
    }
}
