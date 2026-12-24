import Foundation

enum Direction: Equatable {
    case north, east, south, west

    static let all: [Direction] = [.north, .east, .south, .west]

    var offset: Point {
        switch self {
        case .north: return .up
        case .south: return .down
        case .west: return .left
        case .east: return .right
        }
    }

    var reversed: Direction {
        switch self {
        case .north: return .south
        case .south: return .north
        case .west: return .east
        case .east: return .west
        }
    }

    var turnedClockwise: Direction {
        switch self {
        case .north: return .east
        case .east: return .south
        case .south: return .west
        case .west: return .north
        }
    }

    var turnedAntiClockwise: Direction {
        switch self {
        case .north: return .west
        case .west: return .south
        case .south: return .east
        case .east: return .north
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

    static func + (lhs: Point, rhs: Point) -> Point {
        Point(x: lhs.x + rhs.x, y: lhs.y + rhs.y)
    }

    static func - (lhs: Point, rhs: Point) -> Point {
        Point(x: lhs.x - rhs.x, y: lhs.y - rhs.y)
    }
}

func parseInput(path: String = "input") -> Set<Point> {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)

    let lines = contents.components(separatedBy: "\n")
    let offset = Point(x: lines[0].count / 2, y: lines.count / 2)

    var infected = Set<Point>()
    for (y, line) in lines.enumerated() {
        for (x, c) in line.enumerated() {
            if c == "#" {
                infected.insert(Point(x: x, y: y) - offset)
            }
        }
    }

    return infected
}

class Virus {
    var board: Set<Point>
    var current: Point = .zero
    var direction: Direction = .north
    var infectionCounter = 0

    init(board: Set<Point>) {
        self.board = board
    }

    func tick() {
        if board.contains(current) {
            direction = direction.turnedClockwise
            board.remove(current)
        } else {
            direction = direction.turnedAntiClockwise
            board.insert(current)
            infectionCounter += 1
        }
        current = current + direction.offset
    }

    func tick(times: Int) {
        for _ in 0..<times {
            tick()
        }
    }
}

class EvolvedVirus {
    enum State {
        case clean
        case weakened
        case flagged
        case infected
    }

    var board: [Point: State]
    var current: Point = .zero
    var direction: Direction = .north
    var infectionCounter = 0

    init(board: Set<Point>) {
        self.board = board.reduce(into: [:]) { acc, p in
            acc[p] = .infected
        }
    }

    func tick() {
        switch board[current, default: .clean] {
        case .clean:
            direction = direction.turnedAntiClockwise
            board[current] = .weakened
        case .weakened:
            infectionCounter += 1
            board[current] = .infected
        case .infected:
            direction = direction.turnedClockwise
            board[current] = .flagged
        case .flagged:
            direction = direction.reversed
            board[current] = .clean
        }

        current = current + direction.offset
    }

    func tick(times: Int) {
        for _ in 0..<times {
            tick()
        }
    }
}

let virus = Virus(board: parseInput())
virus.tick(times: 10_000)
print(virus.infectionCounter)

let evolvedVirus = EvolvedVirus(board: parseInput())
evolvedVirus.tick(times: 10_000_000)
print(evolvedVirus.infectionCounter)
