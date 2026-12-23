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

enum Tile: Equatable {
    case empty
    case vertical
    case horizontal
    case cross
    case letter(Character)

    init(rawValue: Character) {
        switch rawValue {
        case " ":
            self = .empty
        case "|":
            self = .vertical
        case "-":
            self = .horizontal
        case "+":
            self = .cross
        case let x where "ABCDEFGHIJKLMNOPQRSTUVWXYZ".contains(x):
            self = .letter(x)
        default:
            fatalError("Invalid tile [\(rawValue)]")
        }
    }
}

func parseInput(path: String = "input") -> [[Tile]] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)

    return contents.components(separatedBy: "\n").map { line in
        line.compactMap(Tile.init(rawValue:))
    }
}

func getStart(board: [[Tile]]) -> Point {
    for (x, tile) in board[0].enumerated() {
        if tile == .vertical {
            return Point(x: x, y: 0)
        }
    }
    fatalError("No entrance")
}

func traverse(board: [[Tile]]) -> (path: String, steps: Int) {
    let entrance = getStart(board: board)
    var seq = [Character]()
    var steps = 0

    var next: Point? = entrance
    var direction: Direction = .south
    while let prev = next {
        let current = prev + direction.offset
        next = current
        steps += 1
        switch board.getOrDefault(point: current, missing: .empty) {
        case .empty:
            next = nil
        case .letter(let c):
            seq.append(c)
        case .cross:
            for dir in Direction.all {
                let p = current + dir.offset
                if p != prev && board.getOrDefault(point: p, missing: .empty) != .empty {
                    direction = dir
                    break
                }
            }
        default: break
        }
    }

    return (String(seq), steps)
}

let board = parseInput()
print(traverse(board: board))
