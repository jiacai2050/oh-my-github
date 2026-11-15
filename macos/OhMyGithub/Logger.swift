import Foundation

public final class AppLogger: @unchecked Sendable {
    public static let shared = AppLogger()

    private let logFileUrl: URL
    private let fileHandle: FileHandle?
    private let queue = DispatchQueue(label: "net.liujiacai.OhMyGitHub.logger")

    public static var logDirectoryUrl: URL {
        let logsDir = FileManager.default.urls(for: .libraryDirectory, in: .userDomainMask)[0]
            .appendingPathComponent("Logs")
            .appendingPathComponent("OhMyGitHub")
        try? FileManager.default.createDirectory(at: logsDir, withIntermediateDirectories: true)
        return logsDir
    }

    public static var logFilePath: String {
        logDirectoryUrl.appendingPathComponent("OhMyGitHub.log").path
    }

    private init() {
        let fileUrl = URL(fileURLWithPath: Self.logFilePath)
        self.logFileUrl = fileUrl

        if !FileManager.default.fileExists(atPath: fileUrl.path) {
            FileManager.default.createFile(atPath: fileUrl.path, contents: nil)
        }

        self.fileHandle = try? FileHandle(forWritingTo: fileUrl)
        self.fileHandle?.seekToEndOfFile()
    }

    public func log(_ message: String) {
        let timestamp = ISO8601DateFormatter().string(from: Date())
        let formatted = "[\(timestamp)] \(message)\n"

        // Also output to stderr for live terminal monitoring
        fputs(formatted, stderr)

        queue.async { [weak self] in
            guard let self = self, let handle = self.fileHandle, let data = formatted.data(using: .utf8) else { return }
            handle.write(data)
        }
    }
}

public func LogInfo(_ message: String) {
    AppLogger.shared.log("[INFO] " + message)
}

public func LogError(_ message: String) {
    AppLogger.shared.log("[ERROR] " + message)
}
