import Foundation
import AppKit

public enum RepoStatus: String, Codable {
    case notCloned = "not_cloned"
    case clean = "clean"
    case dirty = "dirty"
    case unknown = "unknown"

    public var displayTitle: String {
        switch self {
        case .notCloned: return "Not Cloned"
        case .clean: return "Clean"
        case .dirty: return "Modified"
        case .unknown: return "Unknown"
        }
    }

    public var badgeColor: String {
        switch self {
        case .notCloned: return "secondary"
        case .clean: return "green"
        case .dirty: return "orange"
        case .unknown: return "gray"
        }
    }
}

public struct RepoItem: Identifiable, Codable, Hashable {
    public let id: Int64
    public let full_name: String
    public let description: String
    public let stars: Int64
    public let language: String
    public let is_cloned: Bool
    public let status: RepoStatus
    public let branch: String
    public let local_path: String

    public var name: String {
        full_name.components(separatedBy: "/").last ?? full_name
    }

    public var owner: String {
        full_name.components(separatedBy: "/").first ?? ""
    }

    public func openInTerminal() {
        guard is_cloned else { return }
        let script = "tell application \"Terminal\" to do script \"cd \(local_path)\""
        if let appleScript = NSAppleScript(source: script) {
            var error: NSDictionary?
            appleScript.executeAndReturnError(&error)
        }
    }

    public func openInEmacs() {
        guard is_cloned else { return }
        let task = Process()
        task.launchPath = "/usr/bin/open"
        task.arguments = ["-a", "Emacs", local_path]
        try? task.run()
    }

    public func revealInFinder() {
        guard is_cloned else { return }
        NSWorkspace.shared.selectFile(nil, inFileViewerRootedAtPath: local_path)
    }

    public func openOnGitHub() {
        if let url = URL(string: "https://github.com/\(full_name)") {
            NSWorkspace.shared.open(url)
        }
    }
}

public enum SidebarFilter: Hashable {
    case all
    case uncloned
    case cloned
    case org(String)

    public var title: String {
        switch self {
        case .all: return "All Repositories"
        case .uncloned: return "Uncloned"
        case .cloned: return "Cloned Locally"
        case .org(let name): return name
        }
    }

    public var iconName: String {
        switch self {
        case .all: return "square.grid.2x2"
        case .uncloned: return "arrow.down.circle"
        case .cloned: return "internaldrive"
        case .org: return "building.2"
        }
    }
}
