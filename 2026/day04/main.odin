package main

import "core:container/queue"
import "core:fmt"
import "core:os"
import "core:strings"

read_input :: proc(input: string) -> (content: []string, ok: bool) {
	data, err := os.read_entire_file(input, context.allocator)
	if err != nil do return nil, false

	return strings.split_lines(string(data)), true
}

match :: proc(attempt: []u8, barcode: string) -> bool {
	for i in 0 ..< len(barcode) {
		if barcode[i] == '?' {
			continue
		}
		if barcode[i] != attempt[i % len(attempt)] {
			return false
		}
	}
	return true
}

clone_add :: proc(initial: []u8, next: u8) -> []u8 {
	ret := make([]u8, len(initial) + 1)
	for i in 0 ..< len(initial) {
		ret[i] = initial[i]
	}
	ret[len(initial)] = next
	return ret
}

create_variants :: proc(initial: []u8, barcode: string, q: ^queue.Queue([]u8)) {
	if len(initial) >= len(barcode) {
		return
	}

	variants := "roygbv"
	next_c := barcode[len(initial)]
	if next_c == '?' {
		for i in 0 ..< 6 {
			next_c = variants[i]
			queue.push_back(q, clone_add(initial, next_c))
		}
	} else {
		queue.push_back(q, clone_add(initial, next_c))
	}
}

best_instruction :: proc(barcode: string) -> string {
	guess_size := 1
	q: queue.Queue([]u8)
	queue.init(&q)

	create_variants(nil, barcode, &q)

	for queue.len(q) > 0 {
		current := queue.pop_front(&q)
		if match(current, barcode) {
			return string(current)
		}
		create_variants(current, barcode, &q)
		delete(current)
	}

	return ""
}

find_instructions :: proc(barcodes: []string) -> int {
	acc := 0
	for barcode in barcodes {
		match := best_instruction(barcode)
		acc += len(match)
	}
	return acc
}

try_match :: proc(barcode: []u8, offset: int, step: int) -> bool {
	requirement := barcode[offset]
	for i := offset + step; i < len(barcode); i += step {
		if barcode[i] == '?' {
			continue
		} else if requirement == '?' {
			requirement = barcode[i]
		} else if requirement != barcode[i] {
			return false
		}
	}
	return true
}

try_barcode_size :: proc(barcode: []u8, size: int) -> bool {
	for i in 0 ..< size {
		if !try_match(barcode, i, size) {
			return false
		}
	}
	return true
}

find_barcode_size :: proc(barcode: string) -> int {
	raw := transmute([]u8)barcode
	for size in 1 ..< len(raw) {
		if try_barcode_size(raw, size) {
			return size
		}
	}
	return -1
}

main :: proc() {
	if data, ok := read_input("input"); ok {
		p1 := find_instructions(data)
		p2 := find_barcode_size(strings.join(data, ""))
		fmt.printfln("%d %d", p1, p2)
	}
}
