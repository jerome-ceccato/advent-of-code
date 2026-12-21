import Foundation

enum Generator {
    case a
    case b

    var stepMultiplier: Int64 {
        switch self {
        case .a: return 16807
        case .b: return 48271
        }
    }

    var criteriaModulo: Int64 {
        switch self {
        case .a: return 4
        case .b: return 8
        }
    }

    func step(from n: Int64) -> Int64 {
        return (n * stepMultiplier) % 2_147_483_647
    }

    func matchesCriteria(n: Int64) -> Bool {
        (n % criteriaModulo) == 0
    }

    func stepWithCriteria(from n: Int64) -> Int64 {
        var n = step(from: n)
        while !matchesCriteria(n: n) {
            n = step(from: n)
        }
        return n
    }
}

typealias Generators = (a: Int64, b: Int64)

func stepNext(generators: Generators) -> Generators {
    (a: Generator.a.step(from: generators.a), b: Generator.b.step(from: generators.b))
}

func criteriaNext(generators: Generators) -> Generators {
    (
        a: Generator.a.stepWithCriteria(from: generators.a),
        b: Generator.b.stepWithCriteria(from: generators.b)
    )
}

func parseInput(path: String = "input") -> Generators {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)
    let values = contents.components(separatedBy: "\n").compactMap { line in
        line.components(separatedBy: " ").last.flatMap(Int64.init)
    }
    return (a: values[0], b: values[1])
}

func countMatches(generators: Generators, steps: Int, next: (Generators) -> Generators) -> Int {
    var generators = generators
    var matches = 0
    for _ in 0..<steps {
        generators = next(generators)
        if generators.a & 0xFFFF == generators.b & 0xFFFF {
            matches += 1
        }
    }
    return matches
}

let generators = parseInput()

print(countMatches(generators: generators, steps: 40_000_000, next: stepNext(generators:)))
print(countMatches(generators: generators, steps: 5_000_000, next: criteriaNext(generators:)))
