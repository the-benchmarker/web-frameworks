// swift-tools-version:5.0

import PackageDescription

let package = Package(
    name: "MyServer",
    dependencies: [
        .package(url: "https://github.com/apple/swift-crypto.git", from: "3.0.0"),
        .package(url: "https://github.com/httpswift/swifter.git", .upToNextMinor(from: "1.5.0"))
    ],
    targets: [
        .target(
            name: "server", 
            dependencies: [
                .product(name: "Crypto", package: "swift-crypto"),"Swifter"],
            swiftSettings: [
                // Enable better optimizations when building in Release configuration. Despite the use of
                // the `.unsafeFlags` construct required by SwiftPM, this flag is recommended for Release
                // builds. See <https://github.com/swift-server/guides#building-for-production> for details.
                .unsafeFlags(["-cross-module-optimization"], .when(configuration: .release))
            ]            
            ),
    ]
)
