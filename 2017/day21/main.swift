import Foundation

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

typealias Board = [[Bool]]

struct Pattern {
    let input: Board
    let output: Board

    init(raw: String) {
        let parts = raw.components(separatedBy: " => ")
        input = Board.decode(from: parts[0])
        output = Board.decode(from: parts[1])
    }
}

extension Board {
    static let startingBoard: Board = [
        [false, true, false],
        [false, false, true],
        [true, true, true],
    ]

    static func decode(from raw: String) -> Board {
        return raw.components(separatedBy: "/").map { line in
            line.map { $0 == "#" }
        }
    }

    var flippedHorizontally: Board {
        map { $0.reversed() }
    }

    var flippedVertically: Board {
        reversed()
    }

    var rotated90: Board {
        (0..<self.count).map { y in
            (0..<self[y].count).map { x in
                self[self[y].count - x - 1][y]
            }
        }
    }

    static func make(size: Int) -> Board {
        Board(repeating: [Bool](repeating: false, count: size), count: size)
    }

    func extract(from origin: Point, size: Int) -> Board {
        (0..<size).map { y in
            (0..<size).map { x in
                self[origin.y + y][origin.x + x]
            }
        }
    }

    mutating func write(subBoard: Board, at origin: Point) {
        for (y, line) in subBoard.enumerated() {
            for (x, v) in line.enumerated() {
                self[origin.y + y][origin.x + x] = v
            }
        }
    }

    func expanded(patterns: [Board: Board]) -> Board {
        let subBoardSize: Int
        let outputSubBoardSize: Int

        if count % 2 == 0 {
            subBoardSize = 2
            outputSubBoardSize = 3
        } else {
            subBoardSize = 3
            outputSubBoardSize = 4
        }

        let targetSize = (count / subBoardSize) * outputSubBoardSize
        var result = Board.make(size: targetSize)

        for stepy in 0..<(count / subBoardSize) {
            for stepx in 0..<(count / subBoardSize) {
                let subBoard = extract(
                    from: Point(x: stepx * subBoardSize, y: stepy * subBoardSize),
                    size: subBoardSize
                )

                let outputSubBoard = patterns[subBoard]!
                result.write(
                    subBoard: outputSubBoard,
                    at: Point(x: stepx * outputSubBoardSize, y: stepy * outputSubBoardSize)
                )
            }
        }
        return result
    }

    func inflated(patterns: [Board: Board], times: Int) -> Board {
        (0..<times).reduce(self) { acc, _ in acc.expanded(patterns: patterns) }
    }

    var pixels: Int {
        reduce(0) { acc, line in
            line.reduce(acc) { acc2, v in
                acc2 + (v ? 1 : 0)
            }
        }
    }
}

func parseInput(path: String = "input") -> [Pattern] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)
    return contents.components(separatedBy: "\n").map(Pattern.init(raw:))
}

func buildPatternLookup(patterns: [Pattern]) -> [Board: Board] {
    var lookup: [Board: Board] = [:]
    for p in patterns {
        let flippedVariants = [p.input, p.input.flippedHorizontally, p.input.flippedVertically]
        for variant in flippedVariants {
            var next = variant
            for _ in 0..<4 {
                lookup[next] = p.output
                next = next.rotated90
            }
        }
    }
    return lookup
}

let patterns = parseInput()
let lookup = buildPatternLookup(patterns: patterns)

print(Board.startingBoard.inflated(patterns: lookup, times: 5).pixels)
print(Board.startingBoard.inflated(patterns: lookup, times: 18).pixels)
