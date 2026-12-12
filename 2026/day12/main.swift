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
    let entrance: Point
    let exit: Point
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

    func solveMundane() -> [Side: [Path]] {
        Side.all.reduce(into: [:]) { acc, side in
            let paths = bfs(origin: mundaneEntrance(side: side), walls: mundane, size: size)
            if !paths.isEmpty {
                acc[side] = paths
            }
        }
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

func bfs(origin: Point, walls: [[Bool]], size: Point) -> [Path] {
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
                        Path(entrance: origin, exit: current, exitSide: exitSide, distance: depth)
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

struct DoubleDepthPoint: Hashable {
    let currentDepth: Point
    let subDepth: Point
}

struct DoubleDepthPointDistance: Comparable {
    let currentDepth: Point
    let subDepth: Point
    let distance: Int

    static func < (lhs: DoubleDepthPointDistance, rhs: DoubleDepthPointDistance) -> Bool {
        lhs.distance < rhs.distance
    }
}

// Instead of computing all by default, it should take a entrancePoint and only compute those paths
func solve(
    target: RecRoomId,
    rooms: [RoomId: Room],
    cache: inout [RecRoomId: [Side: [Path]]]
) -> [Side: [Path]] {
    if let cached = cache[target] {
        return cached
    }

    let room = rooms[target.room]!
    if target.depth == 0 {
        let res = room.solveMundane()
        cache[target] = res
        return res
    }

    var result: [Side: [Path]] = [:]
    for side in Side.all {
        var paths: [Path] = []
        for edge in side.allEdges(size: room.size) {

            var knownExits = Set<DoubleDepthPoint>()
            let targetRoomId = room.recursive[edge.y][edge.x]
            let recPath = solve(
                target: RecRoomId(room: targetRoomId, depth: target.depth - 1),
                rooms: rooms,
                cache: &cache
            )

            var queue = Heap<DoubleDepthPointDistance>()
            let cellPaths = recPath[side, default: []]

            for path in cellPaths {
                queue.insert(
                    DoubleDepthPointDistance(
                        currentDepth: edge, subDepth: path.entrance, distance: 0
                    )
                )
            }

            while let current = queue.popMin() {
                let targetRoomId = room.recursive[current.currentDepth.y][current.currentDepth.x]
                let recPath = solve(
                    target: RecRoomId(room: targetRoomId, depth: target.depth - 1),
                    rooms: rooms,
                    cache: &cache
                )

                let cellPaths = recPath[side, default: []]
            }

            let (inside, exits) = cellPaths.splitFilter { path in
                !path.exitSide.pointIsEdge(point: edge, size: room.size)
            }

            // register any unknown exit path
            for exitPath in exits {
                let pointId = DoubleDepthPoint(currentDepth: edge, subDepth: exitPath.exit)
                if !knownExits.contains(pointId) {
                    knownExits.insert(pointId)
                    paths.append(
                        Path(
                            entrance: edge, exit: edge, exitSide: exitPath.exitSide,
                            distance: exitPath.distance
                        )
                    )
                }
            }
        }
    }

    cache[target] = result
    return result
}

let rooms = parseInput()
print(rooms[2].solveMundane())
