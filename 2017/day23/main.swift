import Foundation

enum Instruction {
    enum Value {
        case register(name: Character)
        case scalar(value: Int)

        init(raw: String) {
            if let v = Int(raw) {
                self = .scalar(value: v)
            } else {
                self = .register(name: raw.first!)
            }
        }

        func get(_ registers: [Character: Int]) -> Int {
            switch self {
            case .register(let name):
                return registers[name, default: 0]
            case .scalar(let value):
                return value
            }
        }
    }

    case set(x: Character, y: Value)
    case sub(x: Character, y: Value)
    case mul(x: Character, y: Value)
    case jump(x: Value, y: Value)

    init(raw: String) {
        let parts = raw.components(separatedBy: " ")
        if raw.starts(with: "set") {
            self = .set(x: parts[1].first!, y: Value(raw: parts[2]))
        } else if raw.starts(with: "sub") {
            self = .sub(x: parts[1].first!, y: Value(raw: parts[2]))
        } else if raw.starts(with: "mul") {
            self = .mul(x: parts[1].first!, y: Value(raw: parts[2]))
        } else if raw.starts(with: "jnz") {
            self = .jump(x: Value(raw: parts[1]), y: Value(raw: parts[2]))
        } else {
            fatalError()
        }
    }
}

class Program {
    let instructions: [Instruction]
    var registers: [Character: Int] = [:]
    var ip = 0
    var mulCount: Int = 0

    init(instructions: [Instruction]) {
        self.instructions = instructions
    }

    func run() -> Int {
        while ip >= 0 && ip < instructions.count {
            switch instructions[ip] {
            case .set(let x, let y):
                registers[x] = y.get(registers)
            case .sub(let x, let y):
                registers[x, default: 0] -= y.get(registers)
            case .mul(let x, let y):
                registers[x, default: 0] *= y.get(registers)
                mulCount += 1
            case .jump(let x, let y):
                if x.get(registers) != 0 {
                    ip += y.get(registers) - 1
                }
            }
            ip += 1
        }
        return mulCount
    }
}

func parseInput(path: String = "input") -> [Instruction] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)
    return contents.components(separatedBy: "\n").map(Instruction.init(raw:))
}

let instructions = parseInput()
let program = Program(instructions: instructions)
print(program.run())
print(decodedProgram())

// It counts non-primes between some numbers
func decodedProgram() -> Int {
    // var b = 109900
    // var d = 0
    // var e = 0
    var f = 0
    // var g = 0
    var h = 0

    for b in stride(from: 109900, through: 126900, by: 17) {
        f = 1

        for d in 2..<b {
            if b % d == 0 {
                f = 0
                break
            }
            // for e in 2...b {
            //     if (d * e) == b {
            //         f = 0
            //     }
            // }
        }

        if f == 0 {
            h += 1
        }
    }
    return h
    // repeat {
    //     f = 1

    //     for d in 2...b {
    //         if b % d == 0 {
    //             f = 0
    //         }
    //     }

    // d = 2
    // repeat {
    //     if b % d == 0 {
    //         f = 0
    //     }

    // for e in 2...b {
    //     if (d * e) == b {
    //         f = 0
    //     }
    // }

    // e = 2
    // repeat {
    //     g = (d * e) - b
    //     if g == 0 {
    //         f = 0
    //     }
    //     e += 1
    //     g = e - b
    // } while g != 0
    //     d += 1
    //     g = d - b
    // } while g != 0
    //     if f == 0 {
    //         h += 1
    //     }
    //     g = b - 126900
    //     if g == 0 {
    //         return h
    //     }
    //     b += 17
    // } while true
}
