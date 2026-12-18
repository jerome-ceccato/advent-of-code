import Foundation

enum Direction: Equatable {
    case north, east, south, west

    static let all: [Direction] = [.north, .east, .south, .west]

    var reversed: Direction {
        switch self {
        case .north: return .south
        case .south: return .north
        case .west: return .east
        case .east: return .west
        }
    }

    var offset: Point {
        switch self {
        case .north: return .up
        case .south: return .down
        case .west: return .left
        case .east: return .right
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

enum Tile: Character {
    case empty = "."
    case wall = "#"
    case vertical = "|"
    case horizontal = "-"
    case bottomRight = "F"
    case bottomLeft = "7"
    case topRight = "L"
    case topLeft = "J"

    var printTime: Int {
        switch self {
        case .empty, .wall:
            return 0
        case .vertical:
            return 2
        case .horizontal:
            return 3
        case .bottomRight:
            return 5
        case .bottomLeft:
            return 7
        case .topRight:
            return 11
        case .topLeft:
            return 13
        }
    }

    func blocks(direction: Direction) -> Bool {
        switch self {
        case .empty:
            return false
        case .wall:
            return true
        case .vertical:
            return direction == .west || direction == .east
        case .horizontal:
            return direction == .north || direction == .south
        case .bottomRight:
            return direction == .north || direction == .west
        case .bottomLeft:
            return direction == .north || direction == .east
        case .topRight:
            return direction == .south || direction == .west
        case .topLeft:
            return direction == .south || direction == .east
        }
    }

    func mustConnect(direction: Direction) -> Bool {
        switch self {
        case .empty, .wall:
            return false
        default:
            return !blocks(direction: direction)
        }
    }

    func canConnect(direction: Direction) -> Bool {
        switch self {
        case .empty:
            return true
        case .wall:
            return false
        default:
            return !blocks(direction: direction)
        }
    }

    var connections: [Direction] {
        Direction.all.filter(mustConnect(direction:))
    }
}

func parseInput(path: String = "input") -> [[Tile]] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)

    return contents.components(separatedBy: "\n").map { line in
        line.compactMap(Tile.init(rawValue:))
    }
}

struct Neighbors {
    let north: Tile
    let east: Tile
    let south: Tile
    let west: Tile

    struct Pattern {
        let north: Bool
        let east: Bool
        let south: Bool
        let west: Bool

        var reversed: Pattern {
            Pattern(north: !north, east: !east, south: !south, west: !west)
        }
    }

    init(point: Point, board: [[Tile]]) {
        north = board.getOrDefault(point: point + .up, missing: .wall)
        south = board.getOrDefault(point: point + .down, missing: .wall)
        west = board.getOrDefault(point: point + .left, missing: .wall)
        east = board.getOrDefault(point: point + .right, missing: .wall)
    }

    func get(direction: Direction) -> Tile {
        switch direction {
        case .north: return north
        case .east: return east
        case .south: return south
        case .west: return west
        }
    }

    func check(pattern: Pattern, condition: (Tile) -> (Direction) -> Bool) -> Bool {
        condition(north)(.south) == pattern.north
            && condition(east)(.west) == pattern.east
            && condition(south)(.north) == pattern.south
            && condition(west)(.east) == pattern.west
    }
}

func pattern(_ north: Bool, _ east: Bool, _ south: Bool, _ west: Bool) -> Neighbors.Pattern {
    .init(north: north, east: east, south: south, west: west)
}

func fittingTiles(at current: Point, board: [[Tile]]) -> [Tile] {
    let neighbors = Neighbors(point: current, board: board)

    let rules: [(blockingPattern: Neighbors.Pattern, tile: Tile)] = [
        (pattern(true, false, false, true), .bottomRight),
        (pattern(true, true, false, false), .bottomLeft),
        (pattern(false, false, true, true), .topRight),
        (pattern(false, true, true, false), .topLeft),

        (pattern(true, false, true, false), .horizontal),
        (pattern(false, true, false, true), .vertical),
    ]

    return rules.compactMap { (blockingPattern: Neighbors.Pattern, tile: Tile) in
        if neighbors.check(pattern: blockingPattern, condition: Tile.blocks)
            || neighbors.check(pattern: blockingPattern.reversed, condition: Tile.mustConnect)
        {
            return tile
        } else {
            return nil
        }
    }
}

func acceptableCandidates(at current: Point, board: [[Tile]]) -> [Tile] {
    let neighbors = Neighbors(point: current, board: board)
    let candidates: [Tile] = [
        .horizontal, .vertical, .bottomLeft, .bottomRight, .topLeft, .topRight,
    ]

    return candidates.filter { tile in
        for direction in Direction.all {
            if (neighbors.get(direction: direction).mustConnect(direction: direction.reversed)
                && !tile.canConnect(direction: direction))
                || (tile.mustConnect(direction: direction)
                    && neighbors.get(direction: direction).blocks(direction: direction.reversed))
            {
                return false
            }
        }
        return true
    }
}

func repairObviousTile(board originalBoard: [[Tile]]) -> [[Tile]] {
    var board = originalBoard
    var changed = true
    while changed {
        changed = false

        for y in 0..<board.count {
            for x in 0..<board[y].count {
                if board[y][x] == .empty {
                    let possibleReplacements = fittingTiles(at: Point(x: x, y: y), board: board)
                    if possibleReplacements.count == 1 {
                        board[y][x] = possibleReplacements[0]
                        changed = true
                    }
                }
            }
        }
    }
    return board
}

func findFirstEmpty(board: [[Tile]]) -> Point? {
    for y in 0..<board.count {
        for x in 0..<board[y].count {
            if board[y][x] == .empty {
                return Point(x: x, y: y)
            }
        }
    }
    return nil
}

func getNext(start: Point, visited: inout Set<Point>, board: [[Tile]]) -> Point {
    visited.insert(start)

    let next = board[start.y][start.x].connections.map { start + $0.offset }
    if visited.contains(next[0]) {
        return next[1]
    } else {
        return next[0]
    }
}

func hasLoop(start: Point, board: [[Tile]]) -> Bool {
    let first = board[start.y][start.x].connections
    var left = start + first[0].offset
    var right = start + first[1].offset

    var leftVisited: Set<Point> = [start]
    var rightVisited: Set<Point> = [start]

    while board[left.y][left.x] != .empty && board[right.y][right.x] != .empty {
        if rightVisited.contains(left) || leftVisited.contains(right) {
            return true
        }

        left = getNext(start: left, visited: &leftVisited, board: board)
        right = getNext(start: right, visited: &rightVisited, board: board)
    }
    return false
}

@discardableResult
func repairRecInPlace(board: inout [[Tile]]) -> Bool {
    guard let current = findFirstEmpty(board: board) else {
        return true
    }

    let potentialTiles = acceptableCandidates(at: current, board: board)
    if potentialTiles.isEmpty {
        return false
    }
    for tile in potentialTiles {
        board[current.y][current.x] = tile
        if !hasLoop(start: current, board: board) || findFirstEmpty(board: board) == nil {
            if repairRecInPlace(board: &board) {
                return true
            }
        }
    }
    board[current.y][current.x] = .empty
    return false
}

func printTime(board: [[Tile]]) -> Int {
    var time = 0
    for y in 0..<board.count {
        for x in 0..<board[y].count {
            time += board[y][x].printTime * (1 + y + (x * 1000))
        }
    }
    return time
}

let board = parseInput()
let repaired = repairObviousTile(board: board)
print(printTime(board: repaired))

var fullyRepaired = repaired
repairRecInPlace(board: &fullyRepaired)
print(printTime(board: fullyRepaired))
