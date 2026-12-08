package main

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
  // fmt.printfln("Part 2: %v", solve_1(str, "X"))
}

@(private="file")
solve_1 :: proc(seed: string, start, length: int) -> string {
  n := 0
  password := seed
  for len(password) < start + length {
    password = strings.concatenate({ password, strings.reverse(password[n:n+n+1]) })
    n += 1
  }

  return password[start - 1:start - 1 + length]
}

@(test)
test_solve_1 :: proc(t: ^testing.T) {
  cases := []struct{seed: string, start, length: int, expected: string}{
    {"abcde", 60, 8, "dceacbed"},
  }

  for &c, i in cases {
    got := solve_1(c.seed, c.start, c.length)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}
