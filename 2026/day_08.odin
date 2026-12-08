package main

import "core:math"
import "core:strconv"
import "core:testing"
import "core:path/filepath"
import "core:fmt"
import "core:strings"
import "core:os"

main :: proc() {
  path, path_err := filepath.join({ #directory, "day_08.input" })
  assert(path_err == nil)
  data, err := os.read_entire_file(path, context.allocator)
  assert(err == nil)

  fields := strings.split_multi(string(data), { "Seed: ", "Password start: ", "Password length: ", "\n" })
  assert(len(fields) == 7)

  seed := fields[1]
  start, _ := strconv.parse_int(fields[3])
  length, _ := strconv.parse_int(fields[5])

  fmt.printfln("Part 1: %v", solve_1(seed, start, length))
  fmt.printfln("Part 2: %v", solve_1(seed, start + 100000000000000, length))
}

calc_index_in_prev_block :: proc(i, M: int) -> int {
  if i < M do return i

  // N² - N + 2(M - i) = 0
  D := 1 - 8 * (M - i)
  N := int((1 + math.sqrt(f64(D))) / 2)
  N_start := M + N * (N - 1) / 2
  N_i := i - N_start
  return 2 * N - 2 - N_i
}

@(private="file")
solve_1 :: proc(seed: string, start, length: int) -> string {
  result := make([]u8, length)

  M := len(seed)
  for i in start..<start + length {
    x := i - 1
    for x >= M do x = calc_index_in_prev_block(x, M)
    result[i - start] = seed[x]
  }

  return string(result)
}

@(test)
test_calc_index :: proc(t: ^testing.T) {
  cases := []struct{i, M: int, expected: int}{
    { 5, 5, 0 },
    { 6, 5, 2 },
    { 7, 5, 1 },
    { 8, 5, 4 },
    { 9, 5, 3 },
    { 10, 5, 2 },
  }

  for &c, i in cases {
    got := calc_index_in_prev_block(c.i, c.M)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}

@(test)
test_solve_1 :: proc(t: ^testing.T) {
  cases := []struct{seed: string, start, length: int, expected: string}{
    {"abcde", 60, 8, "dceacbed"},
    {"abcde", 100000000000060, 8, "edebcaac"},
  }

  for &c, i in cases {
    got := solve_1(c.seed, c.start, c.length)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}
