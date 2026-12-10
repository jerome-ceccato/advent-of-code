import Collections
import Foundation

struct Point: Equatable, Hashable {
    let x: Int
    let y: Int

    static let zero = Point(x: 0, y: 0)
    static let up = Point(x: 0, y: -1)
    static let down = Point(x: 0, y: 1)
    static let left = Point(x: -1, y: 0)
    static let right = Point(x: 1, y: 0)

    static let directions = [up, right, down, left]

    static func + (lhs: Point, rhs: Point) -> Point {
        Point(x: lhs.x + rhs.x, y: lhs.y + rhs.y)
    }
}

struct Map {
    let crystals: Set<Point>
    let robots: Set<Point>
    let shelters: Set<Point>
}

struct ReconnaissanceData {
    let robot: Point
    let shelter: Point
    let distanceField: [Point: Int]
}

func parseMap(raw: String) -> Map {
    var walls = Set<Point>()
    var robots = Set<Point>()
    var shields = Set<Point>()

    for (y, line) in raw.components(separatedBy: "\n").enumerated() {
        for (x, c) in line.enumerated() {
            let p = Point(x: x, y: y)
            switch c {
            case "@":
                robots.insert(p)
            case "S":
                shields.insert(p)
            case "#":
                walls.insert(p)
            default: break
            }
        }
    }
    return Map(crystals: walls, robots: robots, shelters: shields)
}

func parseInput(path: String = "input") -> [Map] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)

    return contents.components(separatedBy: "\n\n").map(parseMap(raw:))
}

func buildDistanceField(origin: Point, walls: Set<Point>) -> [Point: Int] {
    var visited = [Point: Int]()
    var queue = [origin]
    var nextQueue: [Point] = []
    var depth = 0

    while !queue.isEmpty {
        while let current = queue.popLast() {
            if visited[current] != nil {
                continue
            }
            visited[current] = depth

            for offset in Point.directions {
                let next = current + offset
                if !walls.contains(next) {
                    nextQueue.append(next)
                }
            }

        }
        depth += 1
        queue = nextQueue
        nextQueue = []
    }

    return visited
}

func pathfind(origin: Point, walls: Set<Point>, targets: Set<Point>) -> ReconnaissanceData {
    let originField = buildDistanceField(origin: origin, walls: walls)
    let shelter = targets.first { originField[$0] != nil }!
    let shelterField = buildDistanceField(origin: shelter, walls: walls)

    return ReconnaissanceData(robot: origin, shelter: shelter, distanceField: shelterField)
}

func recon(maps: [Map]) -> [[ReconnaissanceData]] {
    maps.map { map in
        map.robots.map { pathfind(origin: $0, walls: map.crystals, targets: map.shelters) }
    }
}

func p1(data: [[ReconnaissanceData]]) -> Int {
    return data.reduce(1) { acc, group in
        acc * group.reduce(0) { acc2, map in acc2 + map.distanceField[map.robot]! }
    }
}

struct Configuration: Comparable {
    let points: [Point]
    let depth: Int
    let cost: Int

    static func < (lhs: Configuration, rhs: Configuration) -> Bool {
        lhs.cost < rhs.cost
    }

    func potentialMinDepth(given group: [ReconnaissanceData]) -> Int {
        var minDistance = -1
        for i in 0..<points.count {
            minDistance = max(minDistance, group[i].distanceField[points[i]]!)
        }
        return depth + minDistance
    }
}

func checkFinished(robots: [Point], group: [ReconnaissanceData]) -> Bool {
    for i in 0..<robots.count {
        if robots[i] != group[i].shelter {
            return false
        }
    }
    return true
}

func getCost(robots: [Point], depth: Int, group: [ReconnaissanceData]) -> Int {
    var acc = 0
    for i in 0..<robots.count {
        let weight = group[i].distanceField[robots[i]]!
        acc += weight
    }
    return acc + depth
}

func broadcast(group: [ReconnaissanceData]) -> Int {
    var visited = [[Point]: Int]()
    var queue = Heap<Configuration>()
    queue.insert(Configuration(points: group.map { $0.robot }, depth: 0, cost: 0))

    var bestDepth = 1000

    while let current = queue.popMin() {
        if checkFinished(robots: current.points, group: group) {
            if current.depth < bestDepth {
                bestDepth = current.depth
            }
            continue
        }

        if current.potentialMinDepth(given: group) >= bestDepth {
            continue
        }
        if visited[current.points, default: 100000] < current.depth {
            continue
        }
        visited[current.points] = current.depth

        for offset in Point.directions {
            var wasted = 0
            let next = current.points.enumerated().map { (i, point) in
                let test = point + offset
                if group[i].distanceField[test] == nil {
                    wasted += 1
                    return point
                }
                return test
            }

            if next != current.points {
                let nextConfig = Configuration(
                    points: next,
                    depth: current.depth + 1,
                    cost: getCost(robots: next, depth: current.depth + 1, group: group)
                )
                if nextConfig.potentialMinDepth(given: group) < bestDepth
                    && visited[next, default: 100000] > nextConfig.depth
                {
                    queue.insert(nextConfig)
                }
            }
        }

    }
    return bestDepth
}

let maps = parseInput()
let reconData = recon(maps: maps)

print(p1(data: reconData))
print(reconData.map(broadcast(group:)).reduce(1, *))
