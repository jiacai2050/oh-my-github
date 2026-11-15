import SwiftUI
import AppKit

final class AppDelegate: NSObject, NSApplicationDelegate {
    func applicationDidFinishLaunching(_ notification: Notification) {
        if CommandLine.arguments.contains("--test-sync") {
            Task { @MainActor in
                let state = AppState()
                await state.syncFromGitHub()
                print("TEST_SYNC_RESULT_COUNT=\(state.repositories.count)")
                exit(0)
            }
            return
        }

        // Force app to be a regular GUI application with Dock icon and menu bar
        NSApp.setActivationPolicy(.regular)
        NSApp.activate(ignoringOtherApps: true)

        DispatchQueue.main.asyncAfter(deadline: .now() + 0.1) {
            if let window = NSApp.windows.first(where: { !($0 is NSPanel) && !($0.className.contains("StatusBar")) }) ?? NSApp.windows.first {
                window.makeKeyAndOrderFront(nil)
            }
        }
    }

    func applicationShouldHandleReopen(_ sender: NSApplication, hasVisibleWindows flag: Bool) -> Bool {
        if !flag {
            for window in sender.windows {
                if !(window is NSPanel) {
                    window.makeKeyAndOrderFront(nil)
                    break
                }
            }
        }
        return true
    }
}

@main
struct OhMyGithubApp: App {
    @NSApplicationDelegateAdaptor(AppDelegate.self) var appDelegate
    @StateObject private var appState = AppState()

    var body: some Scene {
        WindowGroup("Oh My GitHub Workspace") {
            MainWorkspaceView(state: appState)
                .frame(minWidth: 800, minHeight: 500)
        }
        .windowStyle(.titleBar)
        .windowToolbarStyle(.unified)
        .commands {
            CommandGroup(replacing: .appSettings) {
                Button("Settings...") {
                    appState.showSettings = true
                }
                .keyboardShortcut(",", modifiers: .command)
            }

            CommandGroup(after: .newItem) {
                Button("Refresh Local State") {
                    appState.refreshLocal()
                }
                .keyboardShortcut("r", modifiers: .command)

                Button("Sync GitHub Repositories") {
                    Task {
                        await appState.syncFromGitHub()
                    }
                }
                .keyboardShortcut("r", modifiers: [.command, .shift])
            }
        }

        MenuBarExtra("Oh My GitHub", systemImage: "arrow.triangle.pull") {
            MenuBarQuickSwitcher(state: appState)
        }
        .menuBarExtraStyle(.window)
    }
}
