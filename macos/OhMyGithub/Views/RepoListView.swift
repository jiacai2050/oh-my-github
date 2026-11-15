import SwiftUI

struct RepoListView: View {
    @ObservedObject var state: AppState

    var body: some View {
        VStack(spacing: 0) {
            // Header bar
            HStack {
                Text("\(state.filteredRepositories.count) Repositories")
                    .font(.subheadline)
                    .foregroundColor(.secondary)

                Spacer()

                if let task = state.activeTaskTitle {
                    ProgressView()
                        .controlSize(.small)
                    Text(task)
                        .font(.caption)
                        .foregroundColor(.secondary)
                }

                Button(action: {
                    Task {
                        await state.syncFromGitHub()
                    }
                }) {
                    Label("Sync GitHub", systemImage: "arrow.triangle.2.circlepath")
                }
                .disabled(state.isSyncing)
            }
            .padding(.horizontal, 16)
            .padding(.vertical, 10)
            .background(Color(NSColor.windowBackgroundColor))

            Divider()

            // Repos List
            if state.filteredRepositories.isEmpty {
                VStack(spacing: 12) {
                    Spacer()
                    Image(systemName: "tray")
                        .font(.system(size: 40))
                        .foregroundColor(.secondary)
                    Text("No Matching Repositories")
                        .font(.headline)
                        .foregroundColor(.secondary)
                    if state.token.isEmpty {
                        VStack(spacing: 10) {
                            Text("No valid GitHub Token detected.")
                                .font(.caption)
                                .foregroundColor(.secondary)

                            Button(action: { state.showSettings = true }) {
                                Label("Configure GitHub Token", systemImage: "key.fill")
                            }
                            .buttonStyle(.borderedProminent)
                        }
                        .padding(.top, 6)
                    }
                    Spacer()
                }
                .frame(maxWidth: .infinity, maxHeight: .infinity)
            } else {
                List(selection: $state.selectedRepoId) {
                    ForEach(state.filteredRepositories) { repo in
                        RepoRowView(repo: repo, state: state)
                            .tag(repo.id)
                            .contextMenu {
                                if repo.is_cloned {
                                    Button("Open in Terminal") { repo.openInTerminal() }
                                    Button("Open in Emacs") { repo.openInEmacs() }
                                    Button("Reveal in Finder") { repo.revealInFinder() }
                                    Divider()
                                    Button("Pull Latest") {
                                        Task { await state.pullRepo(repo) }
                                    }
                                } else {
                                    Button("Clone to Local") {
                                        Task { await state.cloneRepo(repo) }
                                    }
                                }
                                Divider()
                                Button("Open on GitHub") { repo.openOnGitHub() }
                            }
                    }
                }
                .listStyle(.inset(alternatesRowBackgrounds: true))
            }
        }
        .searchable(text: $state.searchKeyword, prompt: "Search by repository name or description...")
    }
}

struct RepoRowView: View {
    let repo: RepoItem
    @ObservedObject var state: AppState

    var body: some View {
        HStack(alignment: .center, spacing: 12) {
            // Status Icon Badge
            Circle()
                .fill(statusColor)
                .frame(width: 8, height: 8)

            VStack(alignment: .leading, spacing: 3) {
                HStack(spacing: 6) {
                    Text(repo.full_name)
                        .font(.system(.body, design: .monospaced))
                        .fontWeight(.medium)

                    if !repo.branch.isEmpty {
                        Text(repo.branch)
                            .font(.caption2)
                            .padding(.horizontal, 6)
                            .padding(.vertical, 2)
                            .background(Color.secondary.opacity(0.15))
                            .cornerRadius(4)
                    }
                }

                if !repo.description.isEmpty {
                    Text(repo.description)
                        .font(.caption)
                        .foregroundColor(.secondary)
                        .lineLimit(1)
                }
            }

            Spacer()

            // Meta tags (Language & Stars)
            if !repo.language.isEmpty {
                Text(repo.language)
                    .font(.caption2)
                    .foregroundColor(.secondary)
            }

            HStack(spacing: 3) {
                Image(systemName: "star.fill")
                    .font(.caption2)
                    .foregroundColor(.yellow)
                Text("\(repo.stars)")
                    .font(.caption2)
                    .foregroundColor(.secondary)
            }

            // Quick Action Buttons
            if repo.is_cloned {
                Button(action: {
                    Task { await state.pullRepo(repo) }
                }) {
                    Image(systemName: "arrow.down.circle")
                }
                .buttonStyle(.borderless)
                .help("Fast-forward Pull")

                Button(action: { repo.openInTerminal() }) {
                    Image(systemName: "terminal")
                }
                .buttonStyle(.borderless)
                .help("Open in Terminal")
            } else {
                Button("Clone") {
                    Task { await state.cloneRepo(repo) }
                }
                .buttonStyle(.borderedProminent)
                .controlSize(.small)
            }
        }
        .padding(.vertical, 4)
    }

    private var statusColor: Color {
        switch repo.status {
        case .clean: return .green
        case .dirty: return .orange
        case .notCloned: return .gray.opacity(0.4)
        case .unknown: return .gray
        }
    }
}
