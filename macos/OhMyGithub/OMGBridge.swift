import Foundation
import OMGBridge

public final class OMGClient: @unchecked Sendable {
    private var handle: OMGClientHandle?

    public init(token: String, dbPath: String, workspaceRoot: String) {
        self.handle = omg_client_create(token, dbPath, workspaceRoot)
    }

    deinit {
        if let handle = self.handle {
            omg_client_destroy(handle)
        }
    }

    public func queryRepos(keyword: String? = nil, language: String? = nil) -> [RepoItem] {
        guard let handle = self.handle else { return [] }

        let kwC = keyword?.cString(using: .utf8)
        let langC = language?.cString(using: .utf8)

        guard let cJson = omg_query_repos_json(handle, kwC, langC) else {
            return []
        }
        defer { omg_free_string(cJson) }

        let jsonString = String(cString: cJson)
        guard let data = jsonString.data(using: .utf8) else { return [] }

        do {
            return try JSONDecoder().decode([RepoItem].self, from: data)
        } catch let DecodingError.keyNotFound(key, context) {
            LogError("[OMGBridge] Decoding keyNotFound: \(key.stringValue), path: \(context.codingPath.map { $0.stringValue }.joined(separator: "."))")
            return []
        } catch let DecodingError.typeMismatch(type, context) {
            LogError("[OMGBridge] Decoding typeMismatch for type: \(type), path: \(context.codingPath.map { $0.stringValue }.joined(separator: ".")), head: \(jsonString.prefix(200))")
            return []
        } catch let DecodingError.valueNotFound(type, context) {
            LogError("[OMGBridge] Decoding valueNotFound for type: \(type), path: \(context.codingPath.map { $0.stringValue }.joined(separator: "."))")
            return []
        } catch let DecodingError.dataCorrupted(context) {
            LogError("[OMGBridge] Decoding dataCorrupted: \(context.debugDescription), path: \(context.codingPath.map { $0.stringValue }.joined(separator: "."))")
            return []
        } catch {
            LogError("[OMGBridge] Failed to decode repos JSON: \(error). Raw JSON (len: \(jsonString.count), head: \(jsonString.prefix(120)))")
            return []
        }
    }

    public func syncRepos() async throws {
        guard let handle = self.handle else { throw OMGError.clientNotInitialized }

        try await withCheckedThrowingContinuation { (continuation: CheckedContinuation<Void, Error>) in
            let boxedContinuation = Unmanaged.passRetained(ContinuationBox(continuation)).toOpaque()

            omg_sync_repos_async(handle, { statusCode, payload, userData in
                guard let userData = userData else { return }
                let box = Unmanaged<ContinuationBox<Void>>.fromOpaque(userData).takeRetainedValue()
                LogInfo("[OMGBridge] omg_sync_repos_async callback statusCode: \(statusCode)")
                if statusCode == 0 {
                    box.continuation.resume()
                } else {
                    let errMsg = payload != nil ? String(cString: payload!) : "Unknown error"
                    LogError("[OMGBridge] sync error: \(errMsg)")
                    box.continuation.resume(throwing: OMGError.operationFailed(errMsg))
                }
            }, boxedContinuation)
        }
    }

    public func cloneRepo(fullName: String) async throws {
        guard let handle = self.handle else { throw OMGError.clientNotInitialized }

        try await withCheckedThrowingContinuation { (continuation: CheckedContinuation<Void, Error>) in
            let boxedContinuation = Unmanaged.passRetained(ContinuationBox(continuation)).toOpaque()

            fullName.withCString { namePtr in
                omg_clone_repo_async(handle, namePtr, { statusCode, payload, userData in
                    guard let userData = userData else { return }
                    let box = Unmanaged<ContinuationBox<Void>>.fromOpaque(userData).takeRetainedValue()
                    if statusCode == 0 {
                        box.continuation.resume()
                    } else {
                        let errMsg = payload != nil ? String(cString: payload!) : "Clone failed"
                        box.continuation.resume(throwing: OMGError.operationFailed(errMsg))
                    }
                }, boxedContinuation)
            }
        }
    }

    public func pullRepo(fullName: String) async throws {
        guard let handle = self.handle else { throw OMGError.clientNotInitialized }

        try await withCheckedThrowingContinuation { (continuation: CheckedContinuation<Void, Error>) in
            let boxedContinuation = Unmanaged.passRetained(ContinuationBox(continuation)).toOpaque()

            fullName.withCString { namePtr in
                omg_pull_repo_async(handle, namePtr, { statusCode, payload, userData in
                    guard let userData = userData else { return }
                    let box = Unmanaged<ContinuationBox<Void>>.fromOpaque(userData).takeRetainedValue()
                    if statusCode == 0 {
                        box.continuation.resume()
                    } else {
                        let errMsg = payload != nil ? String(cString: payload!) : "Pull failed"
                        box.continuation.resume(throwing: OMGError.operationFailed(errMsg))
                    }
                }, boxedContinuation)
            }
        }
    }
}

private final class ContinuationBox<T> {
    let continuation: CheckedContinuation<T, Error>
    init(_ continuation: CheckedContinuation<T, Error>) {
        self.continuation = continuation
    }
}

public enum OMGError: LocalizedError {
    case clientNotInitialized
    case operationFailed(String)

    public var errorDescription: String? {
        switch self {
        case .clientNotInitialized:
            return "OMG Client is not initialized."
        case .operationFailed(let reason):
            return "Operation failed: \(reason)"
        }
    }
}
