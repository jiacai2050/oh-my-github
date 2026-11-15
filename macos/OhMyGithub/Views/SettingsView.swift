import SwiftUI
import AppKit

public struct SettingsView: View {
    @ObservedObject var state: AppState
    @Environment(\.dismiss) private var dismiss

    @State private var tokenInput: String = ""
    @State private var workspaceInput: String = ""
    @State private var dbPathInput: String = ""
    @State private var isSecured: Bool = true
    @State private var testStatus: String?
    @State private var isTesting: Bool = false

    public init(state: AppState) {
        self.state = state
        _tokenInput = State(initialValue: state.token)
        _workspaceInput = State(initialValue: state.workspaceRoot)
        _dbPathInput = State(initialValue: state.dbPath)
    }

    public var body: some View {
        VStack(spacing: 0) {
            // Header
            HStack {
                Text("Settings")
                    .font(.headline)
                Spacer()
                Button("Done") {
                    saveAndClose()
                }
                .keyboardShortcut(.defaultAction)
            }
            .padding(.horizontal, 20)
            .padding(.top, 16)
            .padding(.bottom, 12)

            Divider()

            ScrollView {
                VStack(spacing: 16) {
                    // Section 1: GitHub Token
                    GroupBox {
                        VStack(alignment: .leading, spacing: 10) {
                            HStack {
                                Text("GitHub Token")
                                    .font(.subheadline)
                                    .fontWeight(.semibold)
                                Spacer()
                                if let source = state.tokenSourceDescription {
                                    Text("Source: \(source)")
                                        .font(.caption)
                                        .foregroundColor(.secondary)
                                }
                            }

                            HStack {
                                if isSecured {
                                    SecureField("ghp_xxxx or github_pat_xxxx", text: $tokenInput)
                                        .textFieldStyle(.roundedBorder)
                                        .font(.system(.body, design: .monospaced))
                                } else {
                                    TextField("ghp_xxxx or github_pat_xxxx", text: $tokenInput)
                                        .textFieldStyle(.roundedBorder)
                                        .font(.system(.body, design: .monospaced))
                                }

                                Button(action: { isSecured.toggle() }) {
                                    Image(systemName: isSecured ? "eye" : "eye.slash")
                                        .foregroundColor(.secondary)
                                }
                                .buttonStyle(.plain)
                            }

                            HStack(spacing: 12) {
                                Button("Read from gh CLI") {
                                    let ghToken = AppState.fetchGhCliToken()
                                    if !ghToken.isEmpty {
                                        tokenInput = ghToken
                                        testStatus = "Token retrieved from gh CLI"
                                    } else {
                                        testStatus = "gh CLI not found or not logged in"
                                    }
                                }
                                .font(.caption)

                                Button("Test Connection") {
                                    Task {
                                        await testConnection()
                                    }
                                }
                                .font(.caption)
                                .disabled(tokenInput.trimmingCharacters(in: .whitespacesAndNewlines).isEmpty || isTesting)

                                if isTesting {
                                    ProgressView()
                                        .controlSize(.small)
                                }

                                Spacer()
                            }

                            if let status = testStatus {
                                Text(status)
                                    .font(.caption)
                                    .foregroundColor(status.contains("!") || status.contains("successful") ? .green : (status.contains("failed") || status.contains("error") ? .red : .secondary))
                            }

                            Text("Note: A Personal Access Token (PAT) with repo and read:org scopes is recommended.")
                                .font(.caption2)
                                .foregroundColor(.secondary)
                        }
                        .padding(8)
                    }

                    // Section 2: Local Workspace Directory
                    GroupBox {
                        VStack(alignment: .leading, spacing: 10) {
                            Text("Local Workspace Root Directory")
                                .font(.subheadline)
                                .fontWeight(.semibold)

                            HStack {
                                TextField("e.g. ~/gh", text: $workspaceInput)
                                    .textFieldStyle(.roundedBorder)
                                    .font(.system(.body, design: .monospaced))

                                Button("Browse...") {
                                    chooseFolder()
                                }
                            }

                            Text("Repositories are stored under ~/gh/{owner}/{repo} for instant status inspection.")
                                .font(.caption2)
                                .foregroundColor(.secondary)
                        }
                        .padding(8)
                    }

                    // Section 3: SQLite Database File
                    GroupBox {
                        VStack(alignment: .leading, spacing: 10) {
                            Text("SQLite Local Database Path")
                                .font(.subheadline)
                                .fontWeight(.semibold)

                            HStack {
                                TextField("~/Library/Application Support/OhMyGitHub/omg.db", text: $dbPathInput)
                                    .textFieldStyle(.roundedBorder)
                                    .font(.system(.body, design: .monospaced))

                                Button("Browse...") {
                                    chooseDatabaseFile()
                                }
                            }

                            HStack(spacing: 12) {
                                Button("Share with Emacs (~/.emacs.d/omg.db)") {
                                    dbPathInput = NSString(string: "~/.emacs.d/omg.db").expandingTildeInPath
                                }
                                .font(.caption)

                                Button("Reset to Default Path") {
                                    dbPathInput = AppState.defaultDatabasePath()
                                }
                                .font(.caption)

                                Spacer()
                            }

                            Text("Point to ~/.emacs.d/omg.db to seamlessly share repository data between macOS Desktop GUI and Emacs.")
                                .font(.caption2)
                                .foregroundColor(.secondary)
                        }
                        .padding(8)
                    }

                    // Section 4: Logs
                    GroupBox {
                        VStack(alignment: .leading, spacing: 10) {
                            Text("Application Logs")
                                .font(.subheadline)
                                .fontWeight(.semibold)

                            Text(AppLogger.logFilePath)
                                .font(.system(.caption, design: .monospaced))
                                .foregroundColor(.secondary)

                            HStack(spacing: 12) {
                                Button("Reveal in Finder") {
                                    NSWorkspace.shared.selectFile(AppLogger.logFilePath, inFileViewerRootedAtPath: AppLogger.logDirectoryUrl.path)
                                }
                                .font(.caption)

                                Button("Open Log File") {
                                    NSWorkspace.shared.open(URL(fileURLWithPath: AppLogger.logFilePath))
                                }
                                .font(.caption)

                                Spacer()
                            }
                        }
                        .padding(8)
                    }
                }
                .padding(16)
            }

            Divider()

            // Footer
            HStack {
                Spacer()
                Button("Cancel") {
                    dismiss()
                }
                .keyboardShortcut(.cancelAction)

                Button("Save Changes") {
                    saveAndClose()
                }
                .buttonStyle(.borderedProminent)
            }
            .padding(16)
            .background(Color(NSColor.windowBackgroundColor))
        }
        .frame(width: 560, height: 580)
        .onAppear {
            tokenInput = state.token
            workspaceInput = state.workspaceRoot
            dbPathInput = state.dbPath
        }
    }

    private func chooseFolder() {
        let panel = NSOpenPanel()
        panel.canChooseFiles = false
        panel.canChooseDirectories = true
        panel.canCreateDirectories = true
        panel.allowsMultipleSelection = false
        panel.prompt = "Select"

        if panel.runModal() == .OK, let url = panel.url {
            workspaceInput = url.path
        }
    }

    private func chooseDatabaseFile() {
        let panel = NSOpenPanel()
        panel.canChooseFiles = true
        panel.canChooseDirectories = false
        panel.canCreateDirectories = true
        panel.allowsMultipleSelection = false
        panel.prompt = "Select Database"

        if panel.runModal() == .OK, let url = panel.url {
            dbPathInput = url.path
        }
    }

    private func testConnection() async {
        isTesting = true
        defer { isTesting = false }

        let trimmed = tokenInput.trimmingCharacters(in: .whitespacesAndNewlines)
        guard !trimmed.isEmpty else {
            testStatus = "Token cannot be empty"
            return
        }

        guard let url = URL(string: "https://api.github.com/user") else { return }
        var request = URLRequest(url: url)
        request.setValue("Bearer \(trimmed)", forHTTPHeaderField: "Authorization")
        request.setValue("application/vnd.github+json", forHTTPHeaderField: "Accept")
        request.setValue("OhMyGithub-MacClient", forHTTPHeaderField: "User-Agent")

        do {
            let (data, response) = try await URLSession.shared.data(for: request)
            if let httpRes = response as? HTTPURLResponse {
                if httpRes.statusCode == 200 {
                    if let json = try? JSONSerialization.jsonObject(with: data) as? [String: Any],
                       let login = json["login"] as? String {
                        testStatus = "Connected as \(login)!"
                    } else {
                        testStatus = "Connection successful!"
                    }
                } else {
                    testStatus = "Connection failed (HTTP \(httpRes.statusCode))"
                }
            }
        } catch {
            testStatus = "Connection error: \(error.localizedDescription)"
        }
    }

    private func saveAndClose() {
        let trimmedToken = tokenInput.trimmingCharacters(in: .whitespacesAndNewlines)
        let trimmedWorkspace = workspaceInput.trimmingCharacters(in: .whitespacesAndNewlines)
        let trimmedDb = dbPathInput.trimmingCharacters(in: .whitespacesAndNewlines)

        state.updateSettings(
            token: trimmedToken,
            workspaceRoot: trimmedWorkspace,
            dbPath: trimmedDb.isEmpty ? AppState.defaultDatabasePath() : trimmedDb
        )
        dismiss()
    }
}
