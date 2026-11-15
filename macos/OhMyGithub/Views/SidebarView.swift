import SwiftUI

struct SidebarView: View {
    @ObservedObject var state: AppState

    var body: some View {
        List(selection: $state.selectedFilter) {
            Section("Workspace") {
                NavigationLink(value: SidebarFilter.all) {
                    Label("All Repositories", systemImage: "square.grid.2x2")
                }
                NavigationLink(value: SidebarFilter.uncloned) {
                    Label("Uncloned", systemImage: "arrow.down.circle")
                }
                NavigationLink(value: SidebarFilter.cloned) {
                    Label("Cloned Locally", systemImage: "internaldrive")
                }
            }

            if !state.organizations.isEmpty {
                Section("Accounts & Orgs") {
                    ForEach(state.organizations, id: \.self) { org in
                        NavigationLink(value: SidebarFilter.org(org)) {
                            Label(org, systemImage: "building.2")
                        }
                    }
                }
            }
        }
        .listStyle(.sidebar)
        .safeAreaInset(edge: .bottom) {
            VStack(alignment: .leading, spacing: 6) {
                Divider()
                HStack(spacing: 8) {
                    Image(systemName: "folder")
                        .foregroundColor(.secondary)
                    Text(state.workspaceRoot)
                        .font(.caption2)
                        .foregroundColor(.secondary)
                        .lineLimit(1)
                        .truncationMode(.middle)

                    Spacer()

                    Button(action: { state.showSettings = true }) {
                        Image(systemName: "gearshape")
                            .foregroundColor(.secondary)
                    }
                    .buttonStyle(.plain)
                    .help("Preferences & Token Configuration")
                }
                .padding(.horizontal, 12)
                .padding(.vertical, 8)
            }
        }
    }
}
