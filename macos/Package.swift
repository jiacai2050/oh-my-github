// swift-tools-version: 5.9
import PackageDescription

let package = Package(
    name: "OhMyGithub",
    platforms: [
        .macOS(.v13)
    ],
    products: [
        .executable(name: "OhMyGithub", targets: ["OhMyGithub"])
    ],
    targets: [
        // Standard Apple binaryTarget packaging the Zig core static library (`libomgbridge.a`)
        // and C-ABI headers. SwiftPM natively tracks changes to this framework and triggers
        // incremental relinking automatically without requiring `.unsafeFlags`.
        .binaryTarget(
            name: "OMGBridge",
            path: "../zig-out/OMGBridge.xcframework"
        ),
        .executableTarget(
            name: "OhMyGithub",
            dependencies: ["OMGBridge"],
            path: "OhMyGithub"
        )
    ]
)
