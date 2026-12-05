package main

import "core:strconv"
import "core:testing"
import "core:path/filepath"
import "core:fmt"
import "core:strings"
import "core:os"

main :: proc() {
  path, path_err := filepath.join({ #directory, "day_05.input" })
  assert(path_err == nil)
  data, err := os.read_entire_file(path, context.allocator)
  assert(err == nil)

  str := strings.trim_space(string(data))

  fmt.printfln("Part 1: %v", solve_1(str))
  fmt.printfln("Part 2: %v", solve_2(str))
}


apply_instruction :: proc(value: int, instr: string) -> int {
  value := value

  to_int :: proc(r: u8) -> int { return int(r - '0') }

  if instr == "[bksp]" {
    value /= 10
  } else if instr == "[oct]" {
    buf: [32]byte
    parsed, ok := strconv.parse_int(strconv.write_int(buf[:], i64(value), 8), 10)
    assert(ok)
    value = parsed
  } else if strings.contains(instr, "*") {
    digit := to_int(instr[2])
    value *= digit
  } else if strings.contains(instr, "/") {
    digit := to_int(instr[2])
    value /= digit
  } else if strings.contains(instr, "->") {
    old := instr[1:2]
    new := instr[4:5]

    buf: [32]byte
    s, _ := strings.replace_all(strconv.write_int(buf[:], i64(value), 10), old, new, context.temp_allocator)
    value, _ = strconv.parse_int(s)
  } else {
    digit := to_int(instr[1]) 
    value = value * 10 + digit
  }

  return value
}

@(private="file")
solve_1 :: proc(input: string) -> int {
  values := make(map[int]bool)
  instructions := strings.fields(input)

  for a in instructions {
    value := apply_instruction(0, a)
    for b in instructions {
      value := apply_instruction(value, b)
      for c in instructions {
        value := apply_instruction(value, c)
        values[value] = true
      }
    }
  }

  result := 0
  for k in values {
    result += k
  }

  return result
}

@(private="file")
solve_2 :: proc(input: string) -> int {
  instructions := strings.fields(input)
  values := make(map[int]bool)
  next_values := make([dynamic]int)
  append(&next_values, 0)

  for len(next_values) > 0 {
    value := pop_front(&next_values)
    for i in instructions {
      next := apply_instruction(value, i)
      if next > 9999 do next = value

      if next not_in values {
        values[next] = true
        append(&next_values, next)
      } 
    }
  }

  result := 0
  for k in values do result += k

  return result
}

@(test)
test_solve_1 :: proc(t: ^testing.T) {
  cases := []struct{input: string, expected: int}{
    {"[9] [*9] [/2] [1->9] [oct] [bksp]", 4268},
  }

  for &c, i in cases {
    got := solve_1(c.input)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}

@(test)
test_solve_2 :: proc(t: ^testing.T) {
  cases := []struct{input: string, expected: int}{
    {"[9] [*9] [/2] [1->9] [oct] [bksp]", 35332647},
  }

  for &c, i in cases {
    got := solve_2(c.input)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}
