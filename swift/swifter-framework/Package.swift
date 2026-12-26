// swift-tools-version: 5.9

import PackageDescription

let package = Package(
    name: "SwifterBenchmark",
    dependencies: [
        .package(url: "https://github.com/apple/swift-crypto.git", from: "3.0.0"),
        .package(url: "https://github.com/httpswift/swifter.git", .upToNextMinor(from: "1.5.0")),
    ],
    targets: [
        .executableTarget(
            name: "server",
            dependencies: [
                .product(name: "Crypto", package: "swift-crypto"),
                .product(name: "Swifter", package: "swifter"),
            ],
            swiftSettings: [
                .unsafeFlags(["-cross-module-optimization"], .when(configuration: .release)),
            ]
        ),
    ]
)
