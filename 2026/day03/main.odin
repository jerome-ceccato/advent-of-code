package main

import "core:fmt"
import "core:os"
import "core:strings"

Point :: struct {
	x: int,
	y: int,
}

read_input :: proc(input: string) -> (content: [][]bool, ok: bool) {
	data, err := os.read_entire_file(input, context.allocator)
	if err != nil do return nil, false

	defer delete(data, context.allocator)

	lines := strings.split_lines(string(data))
	result := make([][]bool, len(lines))
	for line, y in lines {
		result[y] = make([]bool, len(line))
		for c, x in line {
			result[y][x] = c == '#'
		}
	}
	return result, true
}

test_squares :: proc(forest: [][]bool, x: int, y: int) -> int {
	if !forest[y][x] {
		return 0
	}

	acc := 0
	for i := 1; (y + i) < len(forest) && (x + i) < len(forest); i += 1 {
		if forest[y][x + i] && forest[y + i][x] && forest[y + i][x + i] {
			acc += 1
		}
	}
	return acc
}

count_squares :: proc(forest: [][]bool) -> int {
	acc := 0
	for y in 0 ..< len(forest) {
		for x in 0 ..< len(forest[y]) {
			acc += test_squares(forest, x, y)
		}
	}
	return acc
}

collect_trees :: proc(forest: [][]bool) -> [dynamic]Point {
	trees := make([dynamic]Point)
	for y in 0 ..< len(forest) {
		for x in 0 ..< len(forest[y]) {
			if forest[y][x] {
				append(&trees, Point{x, y})
			}
		}
	}
	return trees
}

safe_contains :: proc(forest: [][]bool, x: int, y: int) -> bool {
	if y >= 0 && y < len(forest) && x >= 0 && x < len(forest[y]) {
		return forest[y][x]
	}
	return false
}

is_rotated_square :: proc(forest: [][]bool, a: Point, b: Point) -> bool {
	if b.x > a.x && b.y >= a.y {
		dx := b.x - a.x
		dy := b.y - a.y

		return(
			safe_contains(forest, a.x - dy, a.y + dx) &&
			safe_contains(forest, a.x - dy + dx, a.y + dx + dy) \
		)
	}
	return false
}

count_squares_rotated :: proc(forest: [][]bool) -> int {
	acc := 0
	trees := collect_trees(forest)
	defer delete(trees)

	for i in 0 ..< len(trees) {
		for j in (i + 1) ..< len(trees) {
			acc += cast(int)is_rotated_square(forest, trees[i], trees[j])
		}
	}
	return acc
}

main :: proc() {
	if data, ok := read_input("input"); ok {
		p1 := count_squares(data)
		p2 := count_squares_rotated(data)
		fmt.printfln("%d %d", p1, p2)
	}
}
