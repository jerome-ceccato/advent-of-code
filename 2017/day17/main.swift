import Foundation

class LinkedList {
    struct Node {
        let value: Int
        var previous: Int
        var next: Int
    }

    var nodes: [Node]
    var current: Int

    init() {
        nodes = [Node(value: 0, previous: 0, next: 0)]
        current = 0
    }

    func step(times: Int) {
        for _ in 0..<times {
            current = nodes[current].next
        }
    }

    func add(value: Int) {
        let next = Node(value: value, previous: current, next: nodes[current].next)
        nodes.append(next)
        nodes[current].next = nodes.count - 1
        current = nodes.count - 1
    }

    func nextValue() -> Int {
        nodes[nodes[current].next].value
    }

    func findNextFromZero() -> Int {
        nodes[nodes[0].next].value
    }
}

func parseInput(path: String = "input") -> Int {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)
    return Int(contents)!
}

func spinlock(steps: Int) -> Int {
    let list = LinkedList()
    for i in 1...2017 {
        list.step(times: steps)
        list.add(value: i)
    }
    return list.nextValue()
}

func simulatedSpinlock(steps: Int) -> Int {
    var size = 1
    var current = 0
    var result = 0
    for i in 1...50_000_000 {
        let next = (current + steps) % size
        if next == 0 {
            result = i
        }
        current = next + 1
        size += 1
    }
    return result
}

let steps = parseInput()
print(spinlock(steps: steps))
print(simulatedSpinlock(steps: steps))
