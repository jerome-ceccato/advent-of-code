import Foundation

struct Component: Hashable {
    let id: Int
    let left: Int
    let right: Int

    init(id: Int, raw: String) {
        let parts = raw.components(separatedBy: "/")
        self.id = id
        left = Int(parts[0])!
        right = Int(parts[1])!
    }

    func otherPort(from p: Int) -> Int {
        if left == p {
            return right
        } else {
            return left
        }
    }
}

func parseInput(path: String = "input") -> [Component] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)
    return contents.components(separatedBy: "\n").enumerated().map {
        Component(id: $0.offset, raw: $0.element)
    }
}

func makeLookup(components: [Component]) -> [Int: Set<Component>] {
    components.reduce(into: [:]) { acc, c in
        acc[c.left, default: []].insert(c)
        acc[c.right, default: []].insert(c)
    }
}

struct Bridge {
    var size: Int
    var strength: Int
}

func strongestBridge(_ lhs: Bridge, _ rhs: Bridge) -> Bridge {
    if lhs.strength >= rhs.strength {
        return lhs
    } else {
        return rhs
    }
}

func longestBridge(_ lhs: Bridge, _ rhs: Bridge) -> Bridge {
    if lhs.size != rhs.size {
        if lhs.size > rhs.size {
            return lhs
        } else {
            return rhs
        }
    }

    if lhs.strength >= rhs.strength {
        return lhs
    } else {
        return rhs
    }
}

func findBridge(
    used: Set<Int>,
    current: Int,
    acc: Int,
    lookup: [Int: Set<Component>],
    compare: (Bridge, Bridge) -> Bridge
) -> Bridge {
    var best = Bridge(size: used.count, strength: acc)
    for next in lookup[current, default: []] {
        if !used.contains(next.id) {
            let nextUsed = used.union([next.id])
            let rec = findBridge(
                used: nextUsed,
                current: next.otherPort(from: current),
                acc: acc + next.left + next.right,
                lookup: lookup,
                compare: compare
            )

            best = compare(best, rec)
        }
    }
    return best
}

func findBridge(components: [Component], compare: (Bridge, Bridge) -> Bridge) -> Int {
    let lookup = makeLookup(components: components)
    return findBridge(used: [], current: 0, acc: 0, lookup: lookup, compare: compare).strength
}

let components = parseInput()
print(findBridge(components: components, compare: strongestBridge))
print(findBridge(components: components, compare: longestBridge))
