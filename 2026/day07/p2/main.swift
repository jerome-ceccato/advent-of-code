import Foundation

struct Point: Equatable, Hashable {
    let x: Int
    let y: Int

    static let zero = Point(x: 0, y: 0)

    static func + (lhs: Point, rhs: Point) -> Point {
        Point(x: lhs.x + rhs.x, y: lhs.y + rhs.y)
    }

    static func - (lhs: Point, rhs: Point) -> Point {
        Point(x: lhs.x - rhs.x, y: lhs.y - rhs.y)
    }

    static func * (lhs: Point, rhs: Int) -> Point {
        Point(x: lhs.x * rhs, y: lhs.y * rhs)
    }

    static func / (lhs: Point, rhs: Int) -> Point {
        Point(x: lhs.x / rhs, y: lhs.y / rhs)
    }
}

enum Instruction: Equatable {
    case fixed(lhs: String, rhs: Point)
    case offset(lhs: String, rhs: String, c: Point)
    case between(lhs: String, rhsa: String, rhsb: String)

    init(raw: String) {
        let fixedRegex = /(?<lhs>\w+) is at (?<x>-?\+?\d+),(?<y>-?\+?\d+)/
        let offsetRegex = /(?<lhs>\w+) is (?<x>-?\+?\d+),(?<y>-?\+?\d+) from (?<rhs>\w+)/
        let betweenRegex = /(?<lhs>\w+) is between (?<rhsa>\w+) and (?<rhsb>\w+)/

        if let output = try? fixedRegex.wholeMatch(in: raw)?.output {
            self = .fixed(lhs: String(output.lhs), rhs: Point(x: Int(output.x)!, y: Int(output.y)!))
        } else if let output = try? offsetRegex.wholeMatch(in: raw)?.output {
            self = .offset(
                lhs: String(output.lhs),
                rhs: String(output.rhs),
                c: Point(x: Int(output.x)!, y: Int(output.y)!)
            )
        } else if let output = try? betweenRegex.wholeMatch(in: raw)?.output {
            self = .between(
                lhs: String(output.lhs),
                rhsa: String(output.rhsa),
                rhsb: String(output.rhsb)
            )
        } else {
            fatalError("Can't match [\(raw)]")
        }
    }
}

func parseInput(path: String = "input") -> [Instruction] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)

    return contents.components(separatedBy: "\n").map(Instruction.init(raw:))
}

func findRec(target: String, lookup: [String: Set<String>], result: inout Set<String>) {
    if !result.insert(target).inserted {
        return
    }

    for other in lookup[target, default: []] {
        findRec(target: other, lookup: lookup, result: &result)
    }
}

func transformToRelations(instructions: [Instruction]) -> [String: Set<String>] {
    var relations: [String: Set<String>] = [:]
    for e in instructions {
        switch e {
        case .fixed(let lhs, _):
            if !relations.keys.contains(lhs) {
                relations[lhs] = []
            }
        case .offset(let lhs, let rhs, _):
            relations[lhs, default: []].insert(rhs)
            relations[rhs, default: []].insert(lhs)
        case .between(let lhs, let rhsa, let rhsb):
            for pair in [
                (lhs, rhsa), (lhs, rhsb), (rhsa, lhs), (rhsa, rhsb), (rhsb, lhs), (rhsb, rhsa),
            ] {
                relations[pair.0, default: []].insert(pair.1)
            }
        }
    }
    return relations
}

func findAllRelated(to target: String, instructions: [Instruction]) -> Set<String> {
    let relations = transformToRelations(instructions: instructions)
    var related: Set<String> = []
    findRec(target: target, lookup: relations, result: &related)
    return related
}

func purged(instructions: [Instruction], valid: Set<String>) -> [Instruction] {
    instructions.filter { instruction in
        switch instruction {
        case .fixed(let lhs, _):
            return valid.contains(lhs)
        case .offset(let lhs, let rhs, _):
            return valid.contains(lhs) && valid.contains(rhs)
        case .between(let lhs, let rhsa, let rhsb):
            return valid.contains(lhs) && valid.contains(rhsa) && valid.contains(rhsb)
        }
    }
}

func resolveStatic(instructions: [Instruction]) -> (
    resolved: [String: Point], remaining: [Instruction]
) {
    var cache: [String: Point] = [:]
    var current: [Instruction] = []
    var next: [Instruction] = instructions
    while current.count != next.count {
        current = next
        next = current.filter { instruction in
            switch instruction {
            case .fixed(let lhs, let rhs):
                cache[lhs] = rhs
                return false
            case .offset(let lhs, let rhs, let c):
                if let rhsv = cache[rhs] {
                    cache[lhs] = rhsv + c
                    return false
                } else if let lhsv = cache[lhs] {
                    cache[rhs] = lhsv - c
                    return false
                }
                return true
            case .between(let lhs, let rhsa, let rhsb):
                if let rhsav = cache[rhsa], let rhsbv = cache[rhsb] {
                    cache[lhs] = (rhsav + rhsbv) / 2
                    return false
                } else if let lhsv = cache[lhs], let rhsbv = cache[rhsb] {
                    cache[rhsa] = lhsv * 2 - rhsbv
                } else if let lhsv = cache[lhs], let rhsav = cache[rhsa] {
                    cache[rhsb] = lhsv * 2 - rhsav
                }
                return true
            }
        }
    }
    return (cache, current)
}

// Ax + By + Cz (...) = V
struct Equation<Value> {
    let variables: [String: Double]
    let constant: Value
}

func rewriteAsEquations(instructions: [Instruction], solved: [String: Point]) -> [Equation<Point>] {
    instructions.map { i in
        switch i {
        case .fixed:
            fatalError("Leftover unresolved fixed")
        case .offset(let lhs, let rhs, let c):
            // lhs - rhs = c
            return Equation(variables: [lhs: 1, rhs: -1], constant: c)
        case .between(let lhs, let rhsa, let rhsb):
            // lhs = rhsa/2 + rhsb/2
            // rhsa = 2lhs - rhsb
            // rhsb = 2lhs - rhsa
            // rhsa/2 + rhsb/2 - lhs = 0
            if let c = solved[lhs] {
                return Equation(variables: [rhsa: 0.5, rhsb: 0.5], constant: c)
            } else if let c = solved[rhsa] {
                return Equation(variables: [lhs: 2, rhsb: -1], constant: c)
            } else if let c = solved[rhsb] {
                return Equation(variables: [lhs: 2, rhsa: -1], constant: c)
            } else {
                return Equation(variables: [rhsa: 0.5, rhsb: 0.5, lhs: -1], constant: .zero)
            }
        }
    }
}

func split(equations: [Equation<Point>]) -> (x: [Equation<Double>], y: [Equation<Double>]) {
    var x = [Equation<Double>]()
    var y = [Equation<Double>]()
    for eq in equations {
        x.append(Equation(variables: eq.variables, constant: Double(eq.constant.x)))
        y.append(Equation(variables: eq.variables, constant: Double(eq.constant.y)))
    }
    return (x, y)
}

extension Double {
    var isAlmostZero: Bool {
        return abs(self) < 1e-10
    }
}

struct AugmentedMatrix {
    var lookup: [String: Int]

    var coeffs: [[Double]]
    var values: [Double]

    init(from equations: [Equation<Double>], variables: Set<String>) {
        lookup = variables.enumerated().reduce(into: [:]) { acc, elem in
            acc[elem.element] = elem.offset
        }

        coeffs = []
        values = []
        for eq in equations {
            var current = [Double].init(repeating: 0, count: variables.count)
            for (k, v) in eq.variables {
                current[lookup[k]!] = v
            }
            coeffs.append(current)
            values.append(eq.constant)
        }
    }

    private func partialPivot(start: Int, col: Int) -> Int {
        var res = abs(coeffs[start][col])
        var resi = start

        for i in start..<coeffs.count {
            let this = abs(coeffs[i][col])
            if this > res {
                res = this
                resi = i
            }
        }
        return resi
    }

    private mutating func swapRows(a: Int, b: Int) {
        coeffs.swapAt(a, b)
        values.swapAt(a, b)
    }

    mutating func reduce() {
        var row = 0
        var col = 0

        while row < coeffs.count && col < coeffs[row].count {
            // find biggest absolute value for this column
            let i_max = partialPivot(start: row, col: col)

            // skip this column
            if coeffs[i_max][col].isAlmostZero {
                col += 1
                continue
            }

            // use the best row
            swapRows(a: row, b: i_max)

            // set to 0 then apply reverse of the target row
            eliminateColumn(fromRow: row, col: col, rows: (row + 1)..<coeffs.count)

            row += 1
            col += 1
        }
    }

    mutating func eliminateColumn(fromRow row: Int, col: Int, rows: any Sequence<Int>) {
        for i in rows {
            let f = coeffs[i][col] / coeffs[row][col]
            coeffs[i][col] = 0
            for j in (col + 1)..<coeffs[i].count {
                coeffs[i][j] -= coeffs[row][j] * f
            }
            values[i] -= values[row] * f
        }
    }

    mutating func backEliminate() {
        for row in stride(from: coeffs.count - 1, through: 0, by: -1) {
            // Same as reduce but eliminating columns from the bottom up
            if let col = coeffs[row].firstIndex(where: { !$0.isAlmostZero }) {
                eliminateColumn(
                    fromRow: row,
                    col: col,
                    rows: stride(from: row - 1, through: 0, by: -1)
                )
            }
        }
    }

    func find(name: String) -> Double? {
        let col = lookup[name]!
        for row in 0..<coeffs.count {
            if let pivot = coeffs[row].firstIndex(where: { !$0.isAlmostZero }), pivot == col {
                if coeffs[row].count(where: { !$0.isAlmostZero }) == 1 {
                    return values[row] / coeffs[row][col]
                } else {
                    print("More than one unknowns for \(name)")
                    return nil
                }
            }
        }
        return nil
    }
}

let instructions = parseInput()
let useful = findAllRelated(to: "X", instructions: instructions)
let filtered = purged(instructions: instructions, valid: useful)
let (resolved, unresolvable) = resolveStatic(instructions: filtered)
let variables = Set(transformToRelations(instructions: unresolvable).keys).subtracting(
    resolved.keys)

let eqs = rewriteAsEquations(instructions: unresolvable, solved: resolved)
let (eq_x, eq_y) = split(equations: eqs)
let results = [eq_x, eq_y].compactMap { eq in
    var matrix = AugmentedMatrix(from: eq, variables: variables)
    matrix.reduce()
    matrix.backEliminate()
    return matrix.find(name: "X").map(Int.init)
}
print("\(results[0]),\(results[1])")
