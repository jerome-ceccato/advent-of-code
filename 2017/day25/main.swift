import Foundation

struct TuringMachine {
    struct StateLogic {
        struct StateStep {
            let write: Bool
            let move: Int
            let nextState: Character
        }
        let whenFalse: StateStep
        let whenTrue: StateStep
    }

    let startingState: Character
    let steps: Int
    let stateSwitch: [Character: StateLogic]
}

extension TuringMachine.StateLogic.StateStep {
    init(raw: [String]) {
        write = try! /Write the value (?<d>\d)\./.firstMatch(in: raw[0])!.output.d == "1"
        move =
            try! /Move one slot to the (?<dir>\w+)/.firstMatch(in: raw[1])!.output.dir == "right"
            ? 1 : -1
        nextState = try! /Continue with state (?<s>\w)\./.firstMatch(in: raw[2])!.output.s.first!
    }
}

extension TuringMachine.StateLogic {
    init(raw: [String]) {
        whenFalse = .init(raw: Array(raw[1...3]))
        whenTrue = .init(raw: Array(raw[5...7]))
    }

    subscript(_ b: Bool) -> StateStep {
        b ? whenTrue : whenFalse
    }
}

func parseInput(path: String = "input") -> TuringMachine {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)

    let parts = contents.components(separatedBy: "\n\n")
    let header = parts[0].components(separatedBy: "\n")

    let start = try! /Begin in state (?<c>\w)\./.wholeMatch(in: header[0])!.output.c
    let steps = try! /Perform a diagnostic checksum after (?<steps>\d+) steps\./.wholeMatch(
        in: header[1]
    )!.output.steps
    return TuringMachine(
        startingState: start.first!,
        steps: Int(steps)!,
        stateSwitch: parts[1...].reduce(into: [:]) { acc, raw in
            let lines = raw.components(separatedBy: "\n")
            let c = try! /In state (?<c>\w):/.wholeMatch(in: lines[0])!.output.c.first!
            acc[c] = TuringMachine.StateLogic(raw: Array(lines[1...]))
        })
}

extension TuringMachine {
    func run() -> Int {
        var band: Set<Int> = []
        var state = startingState
        var current = 0

        for _ in 0..<steps {
            let logic = stateSwitch[state]![band.contains(current)]
            if logic.write {
                band.insert(current)
            } else {
                band.remove(current)
            }
            current += logic.move
            state = logic.nextState
        }
        return band.count
    }
}

let machine = parseInput()
print(machine.run())
