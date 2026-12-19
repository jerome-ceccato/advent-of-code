import Foundation

struct Scanner {
    let depth: Int
    let range: Int

    func position(at i: Int) -> Int {
        let unrolled = i % ((range - 1) * 2)
        if unrolled >= range {
            return ((range - 1) * 2) - unrolled
        } else {
            return unrolled
        }
    }
}

func parseInput(path: String = "input") -> [Scanner] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)

    return contents.components(separatedBy: "\n").map { line in
        let parts = line.components(separatedBy: ": ")
        return Scanner(depth: Int(parts[0])!, range: Int(parts[1])!)
    }
}

func getSeverity(scanners: [Scanner]) -> Int {
    let lookup = scanners.reduce(into: [:]) { acc, scanner in
        acc[scanner.depth] = scanner
    }

    var severity = 0
    for i in 0...scanners.last!.depth {
        if let scanner = lookup[i] {
            if scanner.position(at: i) == 0 {
                severity += (scanner.depth * scanner.range)
            }
        }
    }
    return severity
}

func isSafe(scanners: [Scanner], lookup: [Int: Scanner], delay: Int) -> Bool {
    for i in 0...scanners.last!.depth {
        if let scanner = lookup[i] {
            if scanner.position(at: i + delay) == 0 {
                return false
            }
        }
    }
    return true
}

func findSafeDelay(scanners: [Scanner]) -> Int {
    let lookup = scanners.reduce(into: [:]) { acc, scanner in
        acc[scanner.depth] = scanner
    }

    return (0...).first { delay in isSafe(scanners: scanners, lookup: lookup, delay: delay) }!
}

let scanners = parseInput()
print(getSeverity(scanners: scanners))
print(findSafeDelay(scanners: scanners))
