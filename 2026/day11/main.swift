import Foundation

func extractValue(from raw: String, pattern: Regex<(Substring, value: Substring)>) -> Int64 {
    Int64(try! pattern.wholeMatch(in: raw)!.value)!
}

struct Condition {
    enum Sign {
        case superior
        case inferior
    }

    let sign: Sign
    let value: Int64

    init(raw: String) {
        if raw.contains(">") {
            sign = .superior
            value = extractValue(from: raw, pattern: /acc > (?<value>-?\d+)/)
        } else {
            sign = .inferior
            value = extractValue(from: raw, pattern: /acc < (?<value>-?\d+)/)
        }
    }

    func match(acc: Int64) -> Bool {
        switch sign {
        case .superior:
            return acc > value
        case .inferior:
            return acc < value
        }
    }

    func isFullyIncluded(range: ClosedRange<Int64>) -> Bool {
        return match(acc: range.lowerBound) && match(acc: range.upperBound)
    }

    func isFullyExcluded(range: ClosedRange<Int64>) -> Bool {
        return !match(acc: range.lowerBound) && !match(acc: range.upperBound)
    }

    func split(range: ClosedRange<Int64>) -> (in: ClosedRange<Int64>, out: ClosedRange<Int64>) {
        switch sign {
        case .superior:
            return (in: (value + 1)...range.upperBound, out: range.lowerBound...value)
        case .inferior:
            return (in: range.lowerBound...(value - 1), out: value...range.upperBound)
        }
    }
}

struct Instruction {
    enum Kind {
        case addition
        case subtraction
    }

    let kind: Kind
    let value: Int64
    let condition: Condition?

    init(raw: String) {
        let parts = raw.components(separatedBy: " if ")

        if parts[0].starts(with: "acc = acc + ") {
            kind = .addition
            value = extractValue(from: parts[0], pattern: /acc = acc \+ (?<value>-?\d+)/)
        } else {
            kind = .subtraction
            value = extractValue(from: parts[0], pattern: /acc = (?<value>-?\d+) - acc/)
        }
        condition = parts.count > 1 ? Condition(raw: parts[1]) : nil
    }

    func execute(acc: Int64) -> Int64 {
        if let condition {
            if !condition.match(acc: acc) {
                return acc
            }
        }
        switch kind {
        case .addition:
            return acc + value
        case .subtraction:
            return value - acc
        }
    }

    private func applyUnconditionally(on r: ClosedRange<Int64>) -> ClosedRange<Int64> {
        switch kind {
        case .addition:
            return (r.lowerBound + value)...(r.upperBound + value)
        case .subtraction:
            return (value - r.upperBound)...(value - r.lowerBound)
        }
    }

    func expand(ranges: [ClosedRange<Int64>: Int]) -> [ClosedRange<Int64>: Int] {
        var output = [ClosedRange<Int64>: Int]()
        for (r, amount) in ranges {
            if let condition {
                if condition.isFullyIncluded(range: r) {
                    output[applyUnconditionally(on: r), default: 0] += amount
                } else if condition.isFullyExcluded(range: r) {
                    output[r, default: 0] += amount
                } else {
                    let (inside, outside) = condition.split(range: r)
                    output[applyUnconditionally(on: inside), default: 0] += amount
                    output[outside, default: 0] += amount
                }
            } else {
                output[applyUnconditionally(on: r), default: 0] += amount
            }
        }
        return output
    }
}

func parseInput(path: String = "input") -> [Instruction] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)

    return contents.components(separatedBy: "\n").map(Instruction.init(raw:))
}

let instructions = parseInput()
print(instructions.reduce(2026) { acc, instruction in instruction.execute(acc: acc) })

let initialRange: ClosedRange<Int64> = -100_000_000_000_000...100_000_000_000_000
let expanded = instructions.reduce([initialRange: 1]) { acc, instruction in
    instruction.expand(ranges: acc)
}
let result = expanded.reduce(0) { acc, elem in acc + (elem.key.contains(2026) ? elem.value : 0) }
print(result)
