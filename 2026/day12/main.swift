import Collections
import Foundation

enum Side: Int {
    case north, east, south, west

    static let all: [Side] = [.north, .east, .south, .west]

    func pointIsEdge(point: Point, size: Point) -> Bool {
        switch self {
        case .north:
            return point.y == 0
        case .south:
            return point.y == (size.y - 1)
        case .west:
            return point.x == 0
        case .east:
            return point.x == (size.x - 1)
        }
    }

    static func exitSides(for point: Point, size: Point) -> [Side] {
        all.filter { side in
            side.pointIsEdge(point: point, size: size)
        }
    }

    func allEdges(size: Point) -> [Point] {
        switch self {
        case .north:
            return (0..<size.x).map { Point(x: $0, y: 0) }
        case .south:
            return (0..<size.x).map { Point(x: $0, y: size.y - 1) }
        case .west:
            return (0..<size.y).map { Point(x: 0, y: $0) }
        case .east:
            return (0..<size.y).map { Point(x: size.x - 1, y: $0) }
        }
    }
}

struct RecursivePoint: Equatable, Hashable {
    let points: [Point]

    init(mundane: Point) {
        points = [mundane]
    }
}

struct Point: Equatable, Hashable {
    let x: Int
    let y: Int

    static let zero = Point(x: 0, y: 0)
    static let up = Point(x: 0, y: -1)
    static let down = Point(x: 0, y: 1)
    static let left = Point(x: -1, y: 0)
    static let right = Point(x: 1, y: 0)

    static let directions = [up, right, down, left]

    static func + (lhs: Point, rhs: Point) -> Point {
        Point(x: lhs.x + rhs.x, y: lhs.y + rhs.y)
    }
}

typealias RoomId = UInt8

struct Path {
    let entrance: RecursivePoint
    let entranceSide: Side
    let exit: RecursivePoint
    let exitSide: Side
    let distance: Int
}

struct Room {
    let name: RoomId
    let size: Point

    let recursive: [[RoomId]]
    let mundane: [[Bool]]

    private func mundaneEntrance(side: Side) -> Point {
        switch side {
        case .north:
            return Point(x: size.x / 2, y: 0)
        case .south:
            return Point(x: size.x / 2, y: size.y - 1)
        case .west:
            return Point(x: 0, y: size.y / 2)
        case .east:
            return Point(x: size.x - 1, y: size.y / 2)
        }
    }

    func solveMundane() -> [Path] {
        Side.all
            .map { side in
                bfs(origin: mundaneEntrance(side: side), side: side, walls: mundane, size: size)
            }
            .flatMap { $0 }
    }
}

extension Array where Element: RandomAccessCollection, Element.Index == Int {
    func hasPoint(_ point: Point) -> Bool {
        return point.y >= 0 && point.y < count && point.x >= 0 && point.x < self[point.y].count
    }

    func getOrDefault(point: Point, missing: Element.Element) -> Element.Element {
        if hasPoint(point) {
            return self[point.y][point.x]
        } else {
            return missing
        }
    }
}

extension Array {
    func splitFilter(filter: (Element) -> Bool) -> (included: [Element], excluded: [Element]) {
        var included = [Element]()
        var excluded = [Element]()

        for item in self {
            if filter(item) {
                included.append(item)
            } else {
                excluded.append(item)
            }
        }

        return (included, excluded)
    }
}

func bfs(origin: Point, side: Side, walls: [[Bool]], size: Point) -> [Path] {
    var visited = Set<Point>()
    var queue = [origin]
    var nextQueue: [Point] = []
    var depth = 0
    var paths: [Path] = []

    while !queue.isEmpty {
        while let current = queue.popLast() {
            if visited.contains(current) {
                continue
            }
            visited.insert(current)

            if current != origin {
                for exitSide in Side.exitSides(for: current, size: size) {
                    paths.append(
                        Path(
                            entrance: RecursivePoint(mundane: origin),
                            entranceSide: side,
                            exit: RecursivePoint(mundane: current),
                            exitSide: exitSide,
                            distance: depth
                        )
                    )
                }
            }

            for offset in Point.directions {
                let next = current + offset
                if !walls.getOrDefault(point: next, missing: true) {
                    nextQueue.append(next)
                }
            }
        }
        depth += 1
        queue = nextQueue
        nextQueue = []
    }

    return paths
}

func parseMap<T>(raw: String, read: (Character) -> T) -> [[T]] {
    raw.components(separatedBy: "\n").map { line in
        line.map(read)
    }
}

func parseRoom(raw: String) -> Room {
    let parts = raw.components(separatedBy: "\n\n")
    let rawName = try? /Room "(?<id>.)":/.wholeMatch(in: parts[0])?.output.id
    let name = Array(rawName!.utf8)[0]

    let recursive = parseMap(raw: parts[1]) { c in Array(c.utf8)[0] }
    let mundane = parseMap(raw: parts[2]) { c in c == "#" }

    return Room(
        name: name,
        size: Point(x: recursive[0].count, y: recursive.count),
        recursive: recursive,
        mundane: mundane
    )
}

func parseInput(path: String = "input") -> [Room] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)

    return contents.components(separatedBy: "\n\n\n").map(parseRoom(raw:))
}

struct RecRoomId: Hashable {
    let room: RoomId
    let depth: Int
}

// struct Entrance: Hashable {
//     let point: Point
//     let side: Side
// }

struct PathfindingItem: Comparable {
    let originalEntrance: Point
    let currentDepth: Point
    let entranceSide: Side
    let distance: Int
    let subDepthEntrance: Point?

    static func < (lhs: PathfindingItem, rhs: PathfindingItem) -> Bool {
        lhs.distance < rhs.distance
    }
}

func solve(
    side: Side,
    target: RecRoomId,
    rooms: [RoomId: Room],
    cache: inout [RecRoomId: [Side: [Path]]]
) -> [Path] {
    if let cached = cache[target, default: [:]][side] {
        return cached
    }

    // Depth 0
    let room = rooms[target.room]!
    if target.depth == 0 {
        let res = room.solveMundane()
        for p in res {
            cache[target, default: [:]][p.entranceSide, default: []].append(p)
        }
        return cache[target, default: [:]][side, default: []]
    }

    // Try any entrance from the target side
    var allPaths: [Path] = []
    for edge in side.allEdges(size: room.size) {
        var queue = Heap<PathfindingItem>()
        queue.insert(
            PathfindingItem(
                currentDepth: edge, entranceSide: side, distance: 0, subDepthEntrance: nil
            )
        )
        while let current = queue.popMin() {
            let subroomId = room.recursive[current.currentDepth.y][current.currentDepth.x]
            let subroom = rooms[subroomId]!

            var paths = solve(
                side: current.entranceSide,
                target: RecRoomId(room: subroomId, depth: target.depth - 1),
                rooms: rooms,
                cache: &cache
            )

            // Drop any that didn't connect
            if let subEntrance = current.subDepthEntrance {
                paths = paths.filter { path in path.entrance == current.subDepthEntrance }
            }

            for path in paths {
                // path is exiting the current map
                if path.exitSide.pointIsEdge(point: current.currentDepth, size: room.size) {
                    allPaths.append(
                        Path(
                            entrance: Point, entranceSide: Side, exit: Point, exitSide: Side,
                            distance: Int))
                }
            }
        }
    }

    // Find all entry points for the given rec room
    let targetRoomId = room.recursive[entrance.point.y][entrance.point.x]
    let targetRoom = rooms[targetRoomId]!

    for edge in entrance.side.allEdges(size: targetRoom.size) {
        let path = solve(
            entrance: Entrance(point: edge, side: entrance.side),
            target: RecRoomId(room: targetRoomId, depth: target.depth - 1),
            rooms: rooms, cache: &cache
        )

        let entrances = Set(path.map(\.entrance))
        for subEntrance in entrances {
            var queue = Heap<DoubleDepthPointDistance>()
            queue.insert(
                DoubleDepthPointDistance(
                    currentDepth: edge, side: entrance.side, subDepth: subEntrance, distance: 0
                )
            )

            // Build all paths for this sub-entrance
            while let current = queue.popMin() {
                let targetRoomId = room.recursive[current.currentDepth.y][current.currentDepth.x]
                let targetRoom = rooms[targetRoomId]!
                let path = solve(
                    entrance: Entrance(point: current.subDepth, side: current.side),
                    target: RecRoomId(room: targetRoomId, depth: target.depth - 1),
                    rooms: rooms, cache: &cache
                )

            }
        }
    }

    cache[target, default: [:]][side] = allPaths
    return allPaths
}

let rooms = parseInput()
print(rooms[2].solveMundane())
