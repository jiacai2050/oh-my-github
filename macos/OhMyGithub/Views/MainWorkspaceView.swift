import SwiftUI

public struct MainWorkspaceView: View {
    @ObservedObject var state: AppState

    public init(state: AppState) {
        self.state = state
    }

    public var body: some View {
        NavigationSplitView {
            SidebarView(state: state)
                .navigationSplitViewColumnWidth(min: 180, ideal: 220, max: 300)
        } content: {
            RepoListView(state: state)
                .navigationSplitViewColumnWidth(min: 350, ideal: 450)
        } detail: {
            RepoDetailView(repo: state.selectedRepo, state: state)
                .navigationSplitViewColumnWidth(min: 260, ideal: 300)
        }
        .toolbar {
            ToolbarItem(placement: .automatic) {
                Button(action: { state.showSettings = true }) {
                    Label("Settings", systemImage: "gearshape")
                }
                .help("Preferences (Token & Local Workspace)")
            }
        }
        .sheet(isPresented: $state.showSettings) {
            SettingsView(state: state)
        }
        .alert("Notice", isPresented: Binding(
            get: { state.errorMessage != nil },
            set: { if !$0 { state.errorMessage = nil } }
        )) {
            Button("OK", role: .cancel) { state.errorMessage = nil }
        } message: {
            Text(state.errorMessage ?? "")
        }
    }
}
