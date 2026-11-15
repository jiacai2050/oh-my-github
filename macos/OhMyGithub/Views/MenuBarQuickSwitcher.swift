import SwiftUI
import AppKit

public struct MenuBarQuickSwitcher: View {
    @ObservedObject var state: AppState
    @State private var query: String = ""

    public init(state: AppState) {
        self.state = state
    }

    public var body: some View {
        VStack(spacing: 0) {
            // Search Input
            HStack {
                Image(systemName: "magnifyingglass")
                    .foregroundColor(.secondary)
                TextField("Search and jump to repository...", text: $query)
                    .textFieldStyle(.plain)
                    .font(.body)
                if !query.isEmpty {
                    Button(action: { query = "" }) {
                        Image(systemName: "xmark.circle.fill")
                            .foregroundColor(.secondary)
                    }
                    .buttonStyle(.plain)
                }
            }
            .padding(12)
            .background(Color(NSColor.controlBackgroundColor))

            Divider()

            // Filtered results
            let results = state.repositories.filter {
                query.isEmpty || $0.full_name.localizedCaseInsensitiveContains(query)
            }.prefix(10)

            if results.isEmpty {
                VStack(spacing: 8) {
                    Spacer()
                    Text("No matching repositories")
                        .foregroundColor(.secondary)
                    Spacer()
                }
                .frame(height: 120)
            } else {
                ScrollView {
                    LazyVStack(spacing: 0) {
                        ForEach(results) { repo in
                            Button(action: {
                                if repo.is_cloned {
                                    repo.openInTerminal()
                                } else {
                                    Task { await state.cloneRepo(repo) }
                                }
                            }) {
                                HStack {
                                    Circle()
                                        .fill(repo.is_cloned ? Color.green : Color.gray.opacity(0.4))
                                        .frame(width: 6, height: 6)

                                    VStack(alignment: .leading, spacing: 2) {
                                        Text(repo.full_name)
                                            .font(.system(.subheadline, design: .monospaced))
                                        Text(repo.is_cloned ? repo.local_path : "Not cloned - click to download")
                                            .font(.caption2)
                                            .foregroundColor(.secondary)
                                            .lineLimit(1)
                                    }

                                    Spacer()

                                    Image(systemName: repo.is_cloned ? "terminal" : "arrow.down.circle")
                                        .foregroundColor(.secondary)
                                }
                                .padding(.horizontal, 12)
                                .padding(.vertical, 8)
                                .contentShape(Rectangle())
                            }
                            .buttonStyle(.plain)
                            Divider()
                        }
                    }
                }
                .frame(maxHeight: 280)
            }

            Divider()

            // Footer
            HStack {
                Button("Open Workspace") {
                    NSApp.activate(ignoringOtherApps: true)
                    for window in NSApp.windows {
                        if !(window is NSPanel) && !(window.className.contains("StatusBar")) {
                            window.makeKeyAndOrderFront(nil)
                            break
                        }
                    }
                }
                .buttonStyle(.borderless)

                Spacer()

                Button("Settings") {
                    NSApp.activate(ignoringOtherApps: true)
                    state.showSettings = true
                    for window in NSApp.windows {
                        if !(window is NSPanel) && !(window.className.contains("StatusBar")) {
                            window.makeKeyAndOrderFront(nil)
                            break
                        }
                    }
                }
                .buttonStyle(.borderless)

                Spacer()

                Button("Refresh") {
                    state.refreshLocal()
                }
                .buttonStyle(.borderless)

                Spacer()

                Button("Quit") {
                    NSApplication.shared.terminate(nil)
                }
                .buttonStyle(.borderless)
            }
            .padding(.horizontal, 12)
            .padding(.vertical, 6)
            .font(.caption)
            .background(Color(NSColor.windowBackgroundColor))
        }
        .frame(width: 360)
    }
}
