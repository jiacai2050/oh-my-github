import SwiftUI

struct RepoDetailView: View {
    let repo: RepoItem?
    @ObservedObject var state: AppState

    var body: some View {
        if let repo = repo {
            VStack(alignment: .leading, spacing: 20) {
                // Header
                VStack(alignment: .leading, spacing: 6) {
                    HStack {
                        Text(repo.full_name)
                            .font(.title2)
                            .fontWeight(.bold)
                        Spacer()
                        Button(action: { repo.openOnGitHub() }) {
                            Image(systemName: "safari")
                        }
                        .help("View on GitHub")
                    }

                    if !repo.description.isEmpty {
                        Text(repo.description)
                            .foregroundColor(.secondary)
                    }
                }

                Divider()

                // Status info
                VStack(alignment: .leading, spacing: 10) {
                    Text("Local Workspace Status")
                        .font(.headline)

                    HStack {
                        Text("Status:")
                            .foregroundColor(.secondary)
                        Text(repo.status.displayTitle)
                            .fontWeight(.medium)
                    }

                    if repo.is_cloned {
                        HStack {
                            Text("Branch:")
                                .foregroundColor(.secondary)
                            Text(repo.branch.isEmpty ? "main" : repo.branch)
                                .font(.system(.body, design: .monospaced))
                        }

                        HStack {
                            Text("Path:")
                                .foregroundColor(.secondary)
                            Text(repo.local_path)
                                .font(.system(.caption, design: .monospaced))
                                .lineLimit(1)
                                .truncationMode(.middle)
                        }
                    }
                }

                Divider()

                // Actions
                VStack(spacing: 12) {
                    if repo.is_cloned {
                        Button(action: {
                            Task { await state.pullRepo(repo) }
                        }) {
                            Label("Pull Latest (Fast-forward)", systemImage: "arrow.triangle.2.circlepath")
                                .frame(maxWidth: .infinity)
                        }
                        .buttonStyle(.borderedProminent)

                        Button(action: { repo.openInTerminal() }) {
                            Label("Open in Terminal", systemImage: "terminal")
                                .frame(maxWidth: .infinity)
                        }
                        .buttonStyle(.bordered)

                        Button(action: { repo.openInEmacs() }) {
                            Label("Open in Emacs", systemImage: "chevron.left.forwardslash.chevron.right")
                                .frame(maxWidth: .infinity)
                        }
                        .buttonStyle(.bordered)

                        Button(action: { repo.revealInFinder() }) {
                            Label("Reveal in Finder", systemImage: "folder")
                                .frame(maxWidth: .infinity)
                        }
                        .buttonStyle(.bordered)
                    } else {
                        Button(action: {
                            Task { await state.cloneRepo(repo) }
                        }) {
                            Label("Clone to Local Workspace", systemImage: "arrow.down.circle.fill")
                                .frame(maxWidth: .infinity)
                        }
                        .buttonStyle(.borderedProminent)
                        .controlSize(.large)
                    }
                }

                Spacer()
            }
            .padding(20)
            .frame(minWidth: 280)
        } else {
            VStack {
                Spacer()
                Text("Select a repository to view details")
                    .foregroundColor(.secondary)
                Spacer()
            }
            .frame(maxWidth: .infinity, maxHeight: .infinity)
        }
    }
}
