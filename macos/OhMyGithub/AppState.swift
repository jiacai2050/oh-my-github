import Foundation
import SwiftUI
import Combine

@MainActor
public final class AppState: ObservableObject {
    @Published public var token: String = ""
    @Published public var workspaceRoot: String = ""
    @Published public var dbPath: String = ""
    @Published public var repositories: [RepoItem] = []
    @Published public var selectedRepoId: Int64?
    @Published public var selectedFilter: SidebarFilter = .all
    @Published public var searchKeyword: String = ""
    @Published public var isSyncing: Bool = false
    @Published public var activeTaskTitle: String? = nil
    @Published public var errorMessage: String?
    @Published public var showSettings: Bool = false
    @Published public var tokenSourceDescription: String?

    private var client: OMGClient?

    public static func defaultDatabasePath() -> String {
        let supportDir = FileManager.default.urls(for: .applicationSupportDirectory, in: .userDomainMask)[0]
            .appendingPathComponent("OhMyGitHub")
        try? FileManager.default.createDirectory(at: supportDir, withIntermediateDirectories: true)
        let newDbUrl = supportDir.appendingPathComponent("omg.db")

        // Seamless migration from legacy path if exists
        let legacyDir = FileManager.default.urls(for: .applicationSupportDirectory, in: .userDomainMask)[0]
            .appendingPathComponent("oh-my-github")
        let legacyDbUrl = legacyDir.appendingPathComponent("omg.db")
        if !FileManager.default.fileExists(atPath: newDbUrl.path) && FileManager.default.fileExists(atPath: legacyDbUrl.path) {
            try? FileManager.default.copyItem(at: legacyDbUrl, to: newDbUrl)
            LogInfo("[AppState] Migrated legacy database to \(newDbUrl.path)")
        }

        return newDbUrl.path
    }

    public init() {
        if let savedWs = UserDefaults.standard.string(forKey: "omg_workspace_root"), !savedWs.isEmpty {
            self.workspaceRoot = NSString(string: savedWs).expandingTildeInPath
        } else {
            self.workspaceRoot = NSString(string: "~/gh").expandingTildeInPath
        }

        if let savedDb = UserDefaults.standard.string(forKey: "omg_database_path"), !savedDb.isEmpty {
            let normalized = savedDb.replacingOccurrences(of: "oh-my-github", with: "OhMyGitHub")
            self.dbPath = NSString(string: normalized).expandingTildeInPath
        } else {
            self.dbPath = Self.defaultDatabasePath()
        }

        let (discToken, source) = Self.discoverTokenWithSource()
        self.token = discToken
        self.tokenSourceDescription = source

        let tokenPreview = discToken.isEmpty ? "empty" : "\(discToken.prefix(4))... (len: \(discToken.count))"
        LogInfo("[AppState] Initialized. Workspace: \(workspaceRoot), Database: \(dbPath), Token source: \(source ?? "none"), Token: \(tokenPreview)")

        self.setupClient()
        self.refreshLocal()
    }

    public static func discoverTokenWithSource() -> (String, String?) {
        if let saved = UserDefaults.standard.string(forKey: "omg_custom_github_token"), !saved.isEmpty {
            return (saved, "Custom Settings")
        }

        let envToken = ProcessInfo.processInfo.environment["GITHUB_TOKEN"] ?? ProcessInfo.processInfo.environment["GH_TOKEN"]
        if let token = envToken, !token.isEmpty {
            return (token, "Environment (GITHUB_TOKEN)")
        }

        let ghToken = fetchGhCliToken()
        if !ghToken.isEmpty {
            return (ghToken, "GitHub CLI (gh)")
        }

        return ("", nil)
    }

    public static func fetchGhCliToken() -> String {
        let process = Process()
        process.launchPath = "/usr/bin/which"
        process.arguments = ["gh"]
        let pipe = Pipe()
        process.standardOutput = pipe
        try? process.run()
        process.waitUntilExit()

        if process.terminationStatus == 0 {
            let ghProcess = Process()
            ghProcess.launchPath = "/bin/sh"
            ghProcess.arguments = ["-c", "gh auth token 2>/dev/null"]
            let tokenPipe = Pipe()
            ghProcess.standardOutput = tokenPipe
            try? ghProcess.run()
            ghProcess.waitUntilExit()

            let data = tokenPipe.fileHandleForReading.readDataToEndOfFile()
            if let tokenStr = String(data: data, encoding: .utf8)?.trimmingCharacters(in: .whitespacesAndNewlines), !tokenStr.isEmpty {
                return tokenStr
            }
        }

        return ""
    }

    public func updateSettings(token: String, workspaceRoot: String, dbPath: String) {
        UserDefaults.standard.set(token, forKey: "omg_custom_github_token")
        UserDefaults.standard.set(workspaceRoot, forKey: "omg_workspace_root")
        UserDefaults.standard.set(dbPath, forKey: "omg_database_path")

        self.token = token
        self.workspaceRoot = NSString(string: workspaceRoot).expandingTildeInPath
        self.dbPath = NSString(string: dbPath).expandingTildeInPath
        self.tokenSourceDescription = token.isEmpty ? nil : "Custom Settings"

        self.setupClient()
        self.refreshLocal()
    }

    public func setupClient() {
        guard !token.isEmpty else { return }

        let dbFileUrl = URL(fileURLWithPath: dbPath)
        let parentDir = dbFileUrl.deletingLastPathComponent()
        try? FileManager.default.createDirectory(at: parentDir, withIntermediateDirectories: true)

        self.client = OMGClient(token: token, dbPath: dbPath, workspaceRoot: workspaceRoot)
    }

    public func refreshLocal() {
        guard let client = self.client else { return }
        self.repositories = client.queryRepos(keyword: searchKeyword.isEmpty ? nil : searchKeyword)
    }

    public func syncFromGitHub() async {
        guard !token.isEmpty else {
            self.showSettings = true
            self.errorMessage = "Please configure a valid GitHub Token before syncing."
            return
        }

        if self.client == nil {
            self.setupClient()
        }

        guard let client = self.client else {
            self.errorMessage = "Client initialization failed. Please check Token or Workspace settings."
            return
        }

        self.isSyncing = true
        self.activeTaskTitle = "Syncing all repositories from GitHub..."
        defer {
            self.isSyncing = false
            self.activeTaskTitle = nil
        }

        do {
            LogInfo("[AppState] Starting client.syncRepos()...")
            try await client.syncRepos()
            LogInfo("[AppState] client.syncRepos() succeeded, refreshing local repos...")
            self.refreshLocal()
            LogInfo("[AppState] Local repos refreshed: \(self.repositories.count) items")
        } catch {
            LogError("[AppState] Sync failed: \(error.localizedDescription)")
            self.errorMessage = "Sync failed: \(error.localizedDescription)"
        }
    }

    public func cloneRepo(_ repo: RepoItem) async {
        guard let client = self.client else { return }
        self.activeTaskTitle = "Cloning \(repo.full_name)..."
        defer { self.activeTaskTitle = nil }

        do {
            try await client.cloneRepo(fullName: repo.full_name)
            self.refreshLocal()
        } catch {
            self.errorMessage = "Clone failed: \(error.localizedDescription)"
        }
    }

    public func pullRepo(_ repo: RepoItem) async {
        guard let client = self.client else { return }
        self.activeTaskTitle = "Pulling \(repo.full_name)..."
        defer { self.activeTaskTitle = nil }

        do {
            try await client.pullRepo(fullName: repo.full_name)
            self.refreshLocal()
        } catch {
            self.errorMessage = "Pull failed: \(error.localizedDescription)"
        }
    }

    public var organizations: [String] {
        let owners = Set(repositories.map { $0.owner })
        return owners.sorted()
    }

    public var filteredRepositories: [RepoItem] {
        var list = repositories
        switch selectedFilter {
        case .all:
            break
        case .uncloned:
            list = list.filter { !$0.is_cloned }
        case .cloned:
            list = list.filter { $0.is_cloned }
        case .org(let org):
            list = list.filter { $0.owner == org }
        }

        if !searchKeyword.isEmpty {
            list = list.filter {
                $0.full_name.localizedCaseInsensitiveContains(searchKeyword) ||
                $0.description.localizedCaseInsensitiveContains(searchKeyword)
            }
        }
        return list
    }

    public var selectedRepo: RepoItem? {
        repositories.first(where: { $0.id == selectedRepoId })
    }
}
