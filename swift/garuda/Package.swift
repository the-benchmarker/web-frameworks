// swift-tools-version:6.2
// 6.2 is Garuda's floor: a borrowed request body is a `Span`.

import PackageDescription

let package = Package(
    name: "server",
    platforms: [.macOS(.v15)],
    dependencies: [
        .package(url: "https://github.com/grepjava/garuda.git", .upToNextMinor(from: "2.2.3")),
    ],
    targets: [
        .executableTarget(
            name: "server",
            dependencies: [
                .product(name: "Garuda", package: "garuda"),
                .product(name: "GarudaUploads", package: "garuda"),
            ]
        ),
    ]
)
