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

    case send(x: Value)
    case set(x: Character, y: Value)
    case add(x: Character, y: Value)
    case mul(x: Character, y: Value)
    case mod(x: Character, y: Value)
    case receive(x: Character)
    case jump(x: Value, y: Value)

    init(raw: String) {
        let parts = raw.components(separatedBy: " ")
        if raw.starts(with: "snd") {
            self = .send(x: Value(raw: parts[1]))
        } else if raw.starts(with: "set") {
            self = .set(x: parts[1].first!, y: Value(raw: parts[2]))
        } else if raw.starts(with: "add") {
            self = .add(x: parts[1].first!, y: Value(raw: parts[2]))
        } else if raw.starts(with: "mul") {
            self = .mul(x: parts[1].first!, y: Value(raw: parts[2]))
        } else if raw.starts(with: "mod") {
            self = .mod(x: parts[1].first!, y: Value(raw: parts[2]))
        } else if raw.starts(with: "rcv") {
            self = .receive(x: parts[1].first!)
        } else if raw.starts(with: "jgz") {
            self = .jump(x: Value(raw: parts[1]), y: Value(raw: parts[2]))
        } else {
            fatalError()
        }
    }

    var isReceive: Bool {
        switch self {
        case .receive: return true
        default: return false
        }
    }
}

class Program {
    let instructions: [Instruction]
    var registers: [Character: Int] = [:]
    var ip = 0
    var lastSentValue: Int?

    init(instructions: [Instruction]) {
        self.instructions = instructions
    }

    func run() -> Int? {
        while ip >= 0 && ip < instructions.count {
            switch instructions[ip] {
            case .send(let x):
                lastSentValue = x.get(registers)
            case .set(let x, let y):
                registers[x] = y.get(registers)
            case .add(let x, let y):
                registers[x, default: 0] += y.get(registers)
            case .mul(let x, let y):
                registers[x, default: 0] *= y.get(registers)
            case .mod(let x, let y):
                registers[x, default: 0] %= y.get(registers)
            case .receive(let x):
                if registers[x, default: 0] != 0 {
                    return lastSentValue
                }
            case .jump(let x, let y):
                if x.get(registers) > 0 {
                    ip += y.get(registers) - 1
                }
            }
            ip += 1
        }
        return nil
    }
}

class RealProgram {
    class Thread {
        let id: Int
        var registers: [Character: Int]
        var ip = 0
        var queue: [Int] = []

        init(id: Int) {
            self.id = id
            self.registers = ["p": id]
        }
    }

    let instructions: [Instruction]
    let threads: [Thread]

    init(instructions: [Instruction]) {
        self.instructions = instructions
        self.threads = [
            Thread(id: 0),
            Thread(id: 1),
        ]
    }

    func run() -> Int {
        var result = 0

        var locked = 0
        while locked < threads.count {
            locked = 0

            for thread in threads {
                if thread.ip < 0 || thread.ip >= instructions.count {
                    locked += 1
                    continue
                }
                switch instructions[thread.ip] {
                case .send(let x):
                    threads[1 - thread.id].queue.append(x.get(thread.registers))
                    if thread.id == 1 {
                        result += 1
                    }
                case .set(let x, let y):
                    thread.registers[x] = y.get(thread.registers)
                case .add(let x, let y):
                    thread.registers[x, default: 0] += y.get(thread.registers)
                case .mul(let x, let y):
                    thread.registers[x, default: 0] *= y.get(thread.registers)
                case .mod(let x, let y):
                    thread.registers[x, default: 0] %= y.get(thread.registers)
                case .receive(let x):
                    if thread.queue.isEmpty {
                        locked += 1
                        continue
                    } else {
                        thread.registers[x] = thread.queue.remove(at: 0)
                    }
                case .jump(let x, let y):
                    if x.get(thread.registers) > 0 {
                        thread.ip += y.get(thread.registers) - 1
                    }
                }
                thread.ip += 1
            }
        }
        return result
    }
}

func parseInput(path: String = "input") -> [Instruction] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)
    return contents.components(separatedBy: "\n").map(Instruction.init(raw:))
}

let instructions = parseInput()
let program = Program(instructions: instructions)
print(program.run() ?? "nil")
let realProgram = RealProgram(instructions: instructions)
print(realProgram.run())
