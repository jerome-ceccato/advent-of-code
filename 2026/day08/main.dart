import 'dart:io';
import 'dart:math';

class Password {
  String seed;
  int start;
  int length;

  Password(this.seed, this.start, this.length);
}

Password readInput(String path) {
  final lines = File(path).readAsLinesSync();

  return Password(
    lines[0].substring("Seed: ".length),
    int.parse(lines[1].substring("Password start: ".length)),
    int.parse(lines[2].substring("Password length: ".length)),
  );
}

String extendSeed(String input, int step) {
  List<String> next = [];
  for (int i = 0; i < step; i++) {
    next.add(input[step - 1 + i]);
  }
  return input + next.reversed.join("");
}

String expand(String seed, int minSize) {
  String current = seed;
  int step = 1;
  while (current.length < minSize) {
    current = extendSeed(current, step);
    step++;
  }
  return current;
}

int stepValue(int n) {
  return (n * (n + 1)) ~/ 2;
}

int getStep(int s) {
  return ((-1 + sqrt(1 + 8 * s)) / 2).ceil();
}

String findReversed(String seed, String expanded, int target) {
  if (target < expanded.length) {
    return expanded[target];
  }

  int step = getStep(target + 1 - seed.length);
  int sizeAtStep = stepValue(step) + seed.length;
  int offset = sizeAtStep - target;
  int next = step - 1 + offset - 1;

  return findReversed(seed, expanded, next);
}

String findPasswordFast(Password pass, String expanded) {
  List<String> chars = [];
  for (int i = pass.start - 1; i < (pass.start - 1 + pass.length); i++)
    chars.add(findReversed(pass.seed, expanded, i));
  return chars.join("");
}

void main() {
  final pass = readInput("input");
  final expanded = expand(pass.seed, pass.start + pass.length);
  final result = expanded.substring(
    pass.start - 1,
    pass.start - 1 + pass.length,
  );
  print(result);

  pass.start += 100000000000000;
  print(findPasswordFast(pass, expanded));
}
