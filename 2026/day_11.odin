package main

import "core:slice"
import "core:math"
import "core:strconv"
import "core:testing"
import "core:path/filepath"
import "core:fmt"
import "core:strings"
import "core:os"

main :: proc() {
  path, path_err := filepath.join({ #directory, "day_11.input" })
  assert(path_err == nil)
  data, err := os.read_entire_file(path, context.allocator)
  assert(err == nil)

  str := strings.trim_space(string(data))

  fmt.printfln("Part 1: %v", solve_1(str, 2026))
}

@(private="file")
solve_1 :: proc(input: string, item: int) -> int {
  input := input
  item := item

  for line in strings.split_lines_iterator(&input) {
    item = eval_line(line, item)
  }

  return item
}

parse :: proc(s: string) -> int {
  r, ok := strconv.parse_int(s)
  assert(ok)
  return r
}

eval_line :: proc(line: string, acc: int) -> int {
  line := strings.trim_space(line)
  fields := strings.fields(line, context.temp_allocator)

  if slice.contains(fields, "if") {
    assert(len(fields) == 9)

    condition := true
    switch fields[7] {
    case ">": condition = acc > parse(fields[8])
    case "<": condition = acc < parse(fields[8])
    }

    if !condition do return acc
  } else {
    assert(len(fields) == 5)
  }

  if strings.contains(line, "acc +") {
    return acc + parse(fields[4])
  }
  if strings.contains(line, " - acc") {
    return parse(fields[2]) - acc
  }

  panic("Unexpected acc position")
}

@(test)
test_solve_1 :: proc(t: ^testing.T) {
  cases := []struct{input: string, item: int, expected: int}{
    {`acc = acc + 48 if acc < 460
      acc = 1538 - acc
      acc = 2109 - acc if acc > 1055
      acc = acc + 513
      acc = acc + -8 if acc > 1554
      acc = 3937 - acc
      acc = 4773 - acc if acc > 2385
      acc = acc + 1 if acc > 2380
      acc = 4765 - acc if acc < 2382
      acc = acc + -1 if acc < 2384
      acc = 4769 - acc if acc < 2385
      acc = acc + -359`, 2026, 3545},
  }

  for &c, i in cases {
    got := solve_1(c.input, c.item)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}
