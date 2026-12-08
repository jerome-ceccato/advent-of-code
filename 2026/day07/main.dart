import 'dart:io';
import 'dart:math';

sealed class RelativePosition {}

class Fixed extends RelativePosition {
  final int x;
  final int y;
  Fixed(this.x, this.y);
}

class Relative extends RelativePosition {
  final String other;
  final int dx;
  final int dy;
  Relative(this.other, this.dx, this.dy);
}

class Between extends RelativePosition {
  final String left;
  final String right;
  Between(this.left, this.right);
}

class Point {
  final int x;
  final int y;

  Point(this.x, this.y);

  @override
  String toString() => "$x;$y";

  Point operator +(Point other) =>
      new Point(this.x + other.x, this.y + other.y);
  Point operator -(Point other) =>
      new Point(this.x - other.x, this.y - other.y);

  static Point midpoint(Point lhs, Point rhs) =>
      new Point((lhs.x + rhs.x) ~/ 2, (lhs.y + rhs.y) ~/ 2);
}

Map<String, List<RelativePosition>> readInput(String path) {
  final result = new Map<String, List<RelativePosition>>();

  final lines = File(path).readAsLinesSync();
  for (final line in lines) {
    if (line.contains(" is at ")) {
      final parts = line.split(" is at ");
      final coords = parts[1].split(",");
      result
          .putIfAbsent(parts[0], () => [])
          .add(Fixed(int.parse(coords[0]), int.parse(coords[1])));
    } else if (line.contains(" is between ")) {
      final parts = line.split(" is between ");
      final others = parts[1].split(" and ");
      result.putIfAbsent(parts[0], () => []).add(Between(others[0], others[1]));
    } else {
      final parts = line.split(" is ");
      final relative = parts[1].split(" from ");
      final coords = relative[0].split(",");
      result
          .putIfAbsent(parts[0], () => [])
          .add(
            Relative(relative[1], int.parse(coords[0]), int.parse(coords[1])),
          );
    }
  }

  return result;
}

/*
Point resolveCoords(
  String target,
  Map<String, RelativePosition> data,
  Map<String, Point> cache,
) {
  return cache.putIfAbsent(
    target,
    () => switch (data[target]!) {
      Fixed(:var x, :var y) => new Point(x, y),
      Relative(:var other, :var dx, :var dy) =>
        resolveCoords(other, data, cache) + new Point(dx, dy),
      Between(:var left, :var right) => Point.midpoint(
        resolveCoords(left, data, cache),
        resolveCoords(right, data, cache),
      ),
    },
  );
}
*/

Point? tryResolveCoords(
  String target,
  Map<String, List<RelativePosition>> data,
  Map<String, Point> cache,
  Set<String> visited,
) {
  if (cache[target] case Point point) {
    return point;
  }

  if (visited.contains(target)) {
    return null;
  }

  visited.add(target);
  if (data[target] case List<RelativePosition> relativePositions) {
    for (final pos in relativePositions) {
      Point? point = switch (pos) {
        Fixed(:var x, :var y) => new Point(x, y),
        Relative(:var other, :var dx, :var dy) => (() {
          final otherCoords = tryResolveCoords(other, data, cache, visited);
          if (otherCoords != null) {
            return otherCoords + new Point(dx, dy);
          } else {
            return null;
          }
        })(),
        Between(:var left, :var right) => (() {
          final l = tryResolveCoords(left, data, cache, visited);
          final r = tryResolveCoords(right, data, cache, visited);

          if (l != null && r != null) {
            return Point.midpoint(l, r);
          } else {
            return null;
          }
        })(),
      };
      if (point != null) {
        cache[target] = point;
        return point;
      }
    }
  }
  return null;
}

void resolveAll(
  Map<String, List<RelativePosition>> data,
  Map<String, Point> cache,
) {
  for (final k in data.keys) {
    tryResolveCoords(k, data, cache, new Set());
  }
}

void showResolved(Map<String, Point> points) {
  int x = points.values.first.x;
  int y = points.values.first.y;

  for (final p in points.values) {
    x = min(x, p.x);
    y = min(y, p.y);
  }

  final offset = new Point(x, y);
  for (final point in points.keys) {
    final adjusted = points[point]! - offset;
    print("$point: $adjusted");
  }
}

Set<String> getUniqueNames(Map<String, List<RelativePosition>> data) {
  final ret = new Set<String>();
  for (final k in data.keys) {
    ret.add(k);
    for (final p in data[k]!) {
      switch (p) {
        case Relative(:var other):
          ret.add(other);
        case Between(:var left, :var right):
          ret.add(left);
          ret.add(right);
        default:
          break;
      }
    }
  }
  return ret;
}

// z3 it is
void yolo(Map<String, List<RelativePosition>> data) {
  final f = File("eqs.smt2").openSync(mode: FileMode.write);
  final names = getUniqueNames(data);
  for (final n in names) {
    f.writeStringSync("(declare-const ${n}x Real)\n");
    f.writeStringSync("(declare-const ${n}y Real)\n");
  }

  for (final k in data.keys) {
    for (final p in data[k]!) {
      switch (p) {
        case Fixed(:var x, :var y):
          f.writeStringSync("(assert (= ${k}x $x))\n");
          f.writeStringSync("(assert (= ${k}y $y))\n");
        case Relative(:var other, :var dx, :var dy):
          f.writeStringSync("(assert (= ${k}x (+ ${other}x $dx)))\n");
          f.writeStringSync("(assert (= ${k}y (+ ${other}y $dy)))\n");
        case Between(:var left, :var right):
          f.writeStringSync(
            "(assert (= ${k}x (/ (+ ${left}x ${right}x) 2)))\n",
          );
          f.writeStringSync(
            "(assert (= ${k}y (/ (+ ${left}y ${right}y) 2)))\n",
          );
      }
    }
  }

  f.closeSync();
}

void main() {
  final points = readInput("input");
  final resolved = new Map<String, Point>();

  resolveAll(points, resolved);
  print(resolved["SHOVEL"]);

  yolo(points);
}
