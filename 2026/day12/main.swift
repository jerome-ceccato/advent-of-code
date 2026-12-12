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

    var mirrored: Side {
        switch self {
        case .north:
            return .south
        case .south:
            return .north
        case .west:
            return .east
        case .east:
            return .west
        }
    }

    var asOffset: Point {
        switch self {
        case .north:
            return Point.up
        case .south:
            return Point.down
        case .west:
            return Point.left
        case .east:
            return Point.right
        }
    }
}

struct RecursivePoint: Equatable, Hashable {
    let points: [Point]

    private init(pts: [Point]) {
        self.points = pts
    }

    static func fromReversedList(lst: [Point]) -> RecursivePoint {
        .init(pts: lst.reversed())
    }

    init(mundane: Point) {
        points = [mundane]
    }

    var currentDepth: Point {
        points.last!
    }

    var withoutHighestDepth: RecursivePoint {
        var next = points
        _ = next.popLast()
        return RecursivePoint(pts: next)
    }

    func addingHigherDepth(point: Point) -> RecursivePoint {
        var next = points
        next.append(point)
        return RecursivePoint(pts: next)
    }

    func mirrored(side: Side, size: Point) -> RecursivePoint {
        RecursivePoint(
            pts: points.map { p in
                switch side {
                case .north:
                    return Point(x: p.x, y: size.y - 1)
                case .south:
                    return Point(x: p.x, y: 0)
                case .west:
                    return Point(x: size.x - 1, y: p.y)
                case .east:
                    return Point(x: 0, y: p.y)
                }
            }
        )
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

struct SidedRecursivePoint: Hashable {
    let point: RecursivePoint
    let side: Side

    var currentDepth: Point { point.currentDepth }

    var withoutHighestDepth: SidedRecursivePoint {
        SidedRecursivePoint(point: point.withoutHighestDepth, side: side)
    }

    func addingHigherDepth(point: Point) -> SidedRecursivePoint {
        SidedRecursivePoint(point: self.point.addingHigherDepth(point: point), side: side)
    }

    func mirrored(size: Point) -> SidedRecursivePoint {
        SidedRecursivePoint(point: point.mirrored(side: side, size: size), side: side.mirrored)
    }
}

struct Path {
    let entrance: SidedRecursivePoint
    let exit: SidedRecursivePoint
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
                            entrance: SidedRecursivePoint(
                                point: RecursivePoint(mundane: origin), side: side
                            ),
                            exit: SidedRecursivePoint(
                                point: RecursivePoint(mundane: current), side: exitSide
                            ),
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

struct PathfindingItem: Comparable {
    let point: SidedRecursivePoint
    let distance: Int

    static func < (lhs: PathfindingItem, rhs: PathfindingItem) -> Bool {
        lhs.distance < rhs.distance
    }
}

class Data {
    let rooms: [RoomId: Room]
    var cache: [RecRoomId: [SidedRecursivePoint: [Path]]]

    init(rooms: [RoomId: Room], cache: [RecRoomId: [SidedRecursivePoint: [Path]]]) {
        self.rooms = rooms
        self.cache = cache
    }
}

func prepare(raw rooms: [Room]) -> Data {
    var roomLookup = [RoomId: Room]()
    var cache = [RecRoomId: [SidedRecursivePoint: [Path]]]()

    for room in rooms {
        roomLookup[room.name] = room

        let res = room.solveMundane()
        for p in res {
            cache[RecRoomId(room: room.name, depth: 0), default: [:]][p.entrance, default: []]
                .append(p)
        }
    }

    return Data(rooms: roomLookup, cache: cache)
}

func solve(
    entrance: SidedRecursivePoint,
    target: RecRoomId,
    data: Data
) -> [Path] {
    if let cached = data.cache[target, default: [:]][entrance] {
        return cached
    }

    // This is pre-cached, so no cache means invalid entrance
    if target.depth == 0 {
        return []
    }

    let currentRoom = data.rooms[target.room]!
    var exits: [SidedRecursivePoint: Int] = [:]

    var queue = Heap<PathfindingItem>()
    queue.insert(PathfindingItem(point: entrance, distance: 0))

    var visited = Set<SidedRecursivePoint>()
    while let current = queue.popMin() {
        if visited.contains(current.point) {
            continue
        }
        visited.insert(current.point)

        let subroomId = currentRoom.recursive[current.point.currentDepth.y][
            current.point.currentDepth.x]
        let subroom = data.rooms[subroomId]!

        let paths = solve(
            entrance: current.point.withoutHighestDepth,
            target: RecRoomId(room: subroomId, depth: target.depth - 1),
            data: data
        )

        for path in paths {
            // path leads to outside current room, record exit
            if path.exit.side.pointIsEdge(point: current.point.currentDepth, size: currentRoom.size)
            {
                let exitPoint = path.exit.addingHigherDepth(point: current.point.currentDepth)
                let distance = current.distance + path.distance
                if distance < exits[exitPoint, default: Int.max] {
                    exits[exitPoint] = distance
                }
            } else {
                // Leads into another square of the current map
                let nextCurrentDepthPoint = current.point.currentDepth + path.exit.side.asOffset
                let nextFullPoint = path.exit.mirrored(size: subroom.size).addingHigherDepth(
                    point: nextCurrentDepthPoint
                )
                queue.insert(
                    PathfindingItem(
                        point: nextFullPoint,
                        distance: current.distance + 1 + path.distance
                    )
                )
            }
        }
    }

    let allPaths = exits.map { item in
        Path(entrance: entrance, exit: item.key, distance: item.value)
    }
    data.cache[target, default: [:]][entrance] = allPaths
    return allPaths
}

func pathfindRec(data: Data, points: [Point], target: RecRoomId, depth: Int, sizey: Int)
    -> Int
{
    var best = Int.max
    for y in 0..<sizey {
        var next = points
        next.append(Point(x: 0, y: y))

        if depth == 0 {
            let paths = solve(
                entrance: SidedRecursivePoint(point: .fromReversedList(lst: next), side: .west),
                target: target,
                data: data)

            for path in paths {
                if path.exit.side == .east {
                    //print(path)
                    best = min(best, path.distance)
                }
            }
        } else {
            best = min(
                best,
                pathfindRec(
                    data: data, points: next, target: target, depth: depth - 1, sizey: sizey)
            )
        }
    }
    return best
}

// Takes about 45s on the example, but it works
func pathfind(data: Data, depth: Int) -> Int {
    pathfindRec(
        data: data,
        points: [],
        target: RecRoomId(room: Array("T".utf8)[0], depth: depth),
        depth: depth,
        sizey: data.rooms.values.first!.size.y
    )
}

// I noticed that the example's solution is the exact middle point, so I just tried that too. Turns out, that's it.
func tryMid(data: Data, depth: Int) -> Int {
    var points: [Point] = []
    for _ in 0...depth {
        points.append(Point(x: 0, y: data.rooms.values.first!.size.y / 2))
    }

    return solve(
        entrance: SidedRecursivePoint(point: .fromReversedList(lst: points), side: .west),
        target: RecRoomId(room: Array("T".utf8)[0], depth: depth),
        data: data
    ).first?.distance ?? -1
}

let data = prepare(raw: parseInput())
// print(pathfind(data: data, depth: 9))
print(tryMid(data: data, depth: 9))
