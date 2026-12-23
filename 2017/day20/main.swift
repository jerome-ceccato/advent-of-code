import Foundation

struct Point: Equatable, Hashable {
    let x: Int
    let y: Int
    let z: Int

    static let zero = Point(x: 0, y: 0, z: 0)

    static func + (lhs: Point, rhs: Point) -> Point {
        Point(x: lhs.x + rhs.x, y: lhs.y + rhs.y, z: lhs.z + rhs.z)
    }

    init(x: Int, y: Int, z: Int) {
        self.x = x
        self.y = y
        self.z = z
    }

    init(raw: String) {
        let regex = /\w=<(?<x>-?\d+),(?<y>-?\d+),(?<z>-?\d+)>/
        let output = try! regex.wholeMatch(in: raw)!.output
        self.init(x: Int(output.x)!, y: Int(output.y)!, z: Int(output.z)!)
    }

    func manhattan(to other: Point) -> Int {
        abs(x - other.x) + abs(y - other.y) + abs(z - other.z)
    }
}

class Particle: CustomStringConvertible {
    let id: Int
    var position: Point
    var velocity: Point
    var acceleration: Point

    init(id: Int, position: Point, velocity: Point, acceleration: Point) {
        self.id = id
        self.position = position
        self.velocity = velocity
        self.acceleration = acceleration
    }

    convenience init(id: Int, raw: String) {
        let parts = raw.components(separatedBy: ", ")
        self.init(
            id: id,
            position: Point(raw: parts[0]),
            velocity: Point(raw: parts[1]),
            acceleration: Point(raw: parts[2])
        )
    }

    var distanceToOrigin: Int {
        position.manhattan(to: .zero)
    }

    var description: String {
        "Particle(id: \(id), pos: \(position))"
    }
}

func parseInput(path: String = "input") -> [Particle] {
    let path = Bundle.module.path(forResource: "input", ofType: nil)!
    let contents = try! String(contentsOfFile: path, encoding: .utf8)
    return contents.components(separatedBy: "\n").enumerated().map { (i, line) in
        Particle.init(id: i, raw: line)
    }
}

func tick(particles: [Particle], times: Int) {
    for _ in 0..<times {
        for particle in particles {
            particle.velocity = particle.velocity + particle.acceleration
            particle.position = particle.position + particle.velocity
        }
    }
}

func removeCollisions(in particles: inout [Particle]) {
    let positions = particles.reduce(into: [Point: Int]()) { acc, p in
        acc[p.position, default: 0] += 1
    }
    particles.removeAll { p in positions[p.position, default: 0] > 1 }
}

func tickAndCollide(particles: inout [Particle], times: Int) {
    for _ in 0..<times {
        tick(particles: particles, times: 1)
        removeCollisions(in: &particles)
    }
}

func closestToOrigin(particles: [Particle]) -> Particle {
    var closest = particles.first!
    for p in particles {
        if p.distanceToOrigin < closest.distanceToOrigin {
            closest = p
        }
    }
    return closest
}

let particles = parseInput()
tick(particles: particles, times: 2000)
print(closestToOrigin(particles: particles).id)

var next = parseInput()
tickAndCollide(particles: &next, times: 2000)
print(next.count)
