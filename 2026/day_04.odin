package main

import "core:testing"
import "core:path/filepath"
import "core:fmt"
import "core:strings"
import "core:os"

main :: proc() {
  path, path_err := filepath.join({ #directory, "day_04.input" })
  assert(path_err == nil)
  data, err := os.read_entire_file(path, context.allocator)
  assert(err == nil)

  str := strings.trim_space(string(data))

  fmt.printfln("Part 1: %v", solve_1(str))
  fmt.printfln("Part 2: %v", solve_2(str))
}

@(private="file")
solve_1 :: proc(input: string) -> int {
  input := input
  result := 0

  for line in strings.split_lines_iterator(&input) {
    result += solve_barcode(strings.trim_space(line))
  }

  return result
}

solve_barcode :: proc(input: string) -> int {
  matches :: proc(src, test: rune) -> bool {
    return src == test || src == '?' || test == '?'
  }

  chunks: for chunk_len in 1..<len(input) {
    for start := 0; start + chunk_len < len(input); start += chunk_len {
      chunk := input[start:start + chunk_len]
      for ch, i in input[start + chunk_len:] {
        if !matches(ch, cast(rune)chunk[i % chunk_len]) do continue chunks
      }
    }

    return chunk_len
  }

  return len(input)
}

@(private="file")
solve_2 :: proc(str: string) -> int {
  input, _ := strings.replace_all(str, "\n", "")
  return solve_barcode(input)
}

@(test)
test_solve_1 :: proc(t: ^testing.T) {
  cases := []struct{input: string, expected: int}{
    {"rgbrgbrgbr", 3},
    {"?rv",        2},
    {"o??v???y",   5},
    {"??bg?v??",   4},
    {"??b?????",   1},
    {"???",        1},
    {`rgbrgbrgbr
      ?rv
      o??v???y
      ??bg?v??
      ??b?????
      ???`, 16},
  }

  for &c, i in cases {
    got := solve_1(c.input)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}

@(test)
test_solve_2 :: proc(t: ^testing.T) {
  cases := []struct{input: string, expected: int}{
    {"rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r", 16}
  }

  for &c, i in cases {
    got := solve_2(c.input)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}
