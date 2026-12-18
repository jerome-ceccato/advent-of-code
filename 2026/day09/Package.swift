// swift-tools-version: 6.0
// The swift-tools-version declares the minimum version of Swift required to build this package.

import PackageDescription

let package = Package(
    name: "aoc2026",
    platforms: [.macOS(.v13)],
    products: [
        .executable(name: "aoc2026", targets: ["aoc2026"])
    ],
    targets: [
        .executableTarget(
            name: "aoc2026",
            path: ".",
            resources: [.copy("./input")]
        )
    ]
)
