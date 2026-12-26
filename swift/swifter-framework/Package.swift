// swift-tools-version: 5.9

import PackageDescription

let package = Package(
    name: "SwifterBenchmark",
    dependencies: [
        .package(url: "https://github.com/apple/swift-crypto.git", from: "4.5.2"),
    ],
    targets: [
        .target(
            name: "Swifter",
            path: "Sources/Swifter",
            exclude: ["LICENSE", "VENDORED.md"]
        ),
        .executableTarget(
            name: "server",
            dependencies: [
                .product(name: "Crypto", package: "swift-crypto"),
                "Swifter",
            ],
            swiftSettings: [
                .unsafeFlags(["-cross-module-optimization"], .when(configuration: .release)),
            ]
        ),
    ]
)
