import Foundation

extension Array {
    func split(at: Int) -> (left: ArraySlice<Element>, right: ArraySlice<Element>) {
        let offset = count - at
        return (left: self[0..<offset], right: self[offset...])
    }
}

enum Move {
    case spin(x: Int)
    case exchange(a: Int, b: Int)
    case partner(a: Character, b: Character)

    init?(raw: String) {
        if let m = try? /s(?<x>\d+)/.wholeMatch(in: raw)?.output, let x = Int(m.x) {
            self = .spin(x: x)
        } else if let m = try? /x(?<a>\d+)\/(?<b>\d+)/.wholeMatch(in: raw)?.output,
            let a = Int(m.a), let b = Int(m.b)
        {
            self = .exchange(a: a, b: b)
        } else if let m = try? /p(?<a>\w)\/(?<b>\w)/.wholeMatch(in: raw)?.output,
            let a = m.a.first, let b = m.b.first
        {
            self = .partner(a: a, b: b)
        } else {
            return nil
        }
    }

    func apply(to programs: [Character]) -> [Character] {
        switch self {
        case .spin(let x):
            let (left, right) = programs.split(at: x)
            return Array(right + left)
        case .exchange(let a, let b):
            var next = programs
            next.swapAt(a, b)
            return next
        case .partner(let a, let b):
            var next = programs
            next.swapAt(programs.firstIndex(of: a)!, programs.firstIndex(of: b)!)
            return next
        }
    }
}

func parseInput(path: String = "input") -> [Move] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)
    return contents.components(separatedBy: ",").compactMap(Move.init(raw:))
}

func perform(moves: [Move], on programs: [Character]) -> [Character] {
    moves.reduce(programs) { acc, move in move.apply(to: acc) }
}

func perform(moves: [Move], on programs: String) -> String {
    String(perform(moves: moves, on: Array(programs)))
}

func performMany(moves: [Move], programs: String, n: Int) -> String {
    var current = Array(programs)
    var seq: [[Character]] = []

    while !seq.contains(current) {
        seq.append(current)
        current = perform(moves: moves, on: current)
    }

    let start = seq.firstIndex(of: current)!
    let seqCount = seq.count - start
    let index = start + ((n - start) % seqCount)

    return String(seq[index])
}

let moves = parseInput()
let programs = "abcdefghijklmnop"
print(perform(moves: moves, on: programs))
print(performMany(moves: moves, programs: programs, n: 1_000_000_000))
