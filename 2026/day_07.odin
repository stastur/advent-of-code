package main

import "core:strconv"
import "core:testing"
import "core:path/filepath"
import "core:fmt"
import "core:strings"
import "core:os"

main :: proc() {
  path, path_err := filepath.join({ #directory, "day_07.input" })
  assert(path_err == nil)
  data, err := os.read_entire_file(path, context.allocator)
  assert(err == nil)

  str := strings.trim_space(string(data))

  fmt.printfln("Part 1: %v", solve_1(str, "SHOVEL"))
  // fmt.printfln("Part 2: %v", solve_1(str, "X"))
}

Position :: [2]int

Relative_Position :: struct {
  from:  string,
  delta: [2]int,
}


Between_Position :: struct {
  a, b: string
}

Parsed_Line :: union { Position, Relative_Position, Between_Position }

@(private="file")
solve_1 :: proc(input: string, search: string) -> [2]int {
  input := input

  parsed_lines := make(map[string]Parsed_Line)

  for line in strings.split_lines_iterator(&input) {
     name, parsed := parse_line(line)
     parsed_lines[name] = parsed
  }

  for {
    search, ok := parsed_lines[search].(Position)
    if ok do return search

    for name, pos in parsed_lines {
      switch t in pos {
      case Position:
        continue
      case Relative_Position:
        if from, ok := parsed_lines[t.from].(Position); ok {
          parsed_lines[name] = from + t.delta
        }
      case Between_Position:
        a, a_ok := parsed_lines[t.a].(Position)
        b, b_ok := parsed_lines[t.b].(Position)

        if a_ok && b_ok do parsed_lines[name] = (a + b) / 2
      }
    }
  }

  return {}
}

parse_line :: proc(line: string) -> (string, Parsed_Line) {
  line := strings.trim_space(line)

  if strings.contains(line, "is at") {
    res := strings.split_multi(line, { " is at " , "," })
    assert(len(res) == 3)

    name, sx, sy := res[0], res[1], res[2]

    pos: Position
    pos.x, _ = strconv.parse_int(sx, 10)
    pos.y, _ = strconv.parse_int(sy, 10)

    return name, pos
  } else if strings.contains(line, "is between") {
    res := strings.split_multi(line, { " is between ", " and "  })
    assert(len(res) == 3)
    name, a, b := res[0], res[1], res[2]

    return name, Between_Position{ a, b }
  } else {
    res := strings.split_multi(line, { " is ", ",", " from " })
    assert(len(res) == 4)
    name, sx, sy, from := res[0], res[1], res[2], res[3]
    pos: Relative_Position
    pos.from = from
    pos.delta.x, _ = strconv.parse_int(sx)
    pos.delta.y, _ = strconv.parse_int(sy)

    return name, pos
  }

  return "", {}
}

@(test)
test_solve_1 :: proc(t: ^testing.T) {
  cases := []struct{input: string, expected: [2]int}{
    {`A is at 10606,13707
      B is +17,-161 from A
      C is -91,+60 from D
      E is at 10379,13888
      G is +0,-0 from H
      SHOVEL is between F and C
      F is at 9960,13817
      D is between E and B`, { 10185,13797 }},
  }

  for &c, i in cases {
    got := solve_1(c.input, "SHOVEL")
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}
