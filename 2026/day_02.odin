package main

import "core:testing"
import "core:path/filepath"
import "core:slice"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:os"


main :: proc() {
  path, path_err := filepath.join({ #directory, "day_02.input" })
  assert(path_err == nil)
  data, err := os.read_entire_file(path, context.allocator)
  assert(err == nil)

  str := strings.trim_space(string(data))

  fmt.printfln("Part 1: %v", solve_1(str))
  fmt.printfln("Part 2: %v", solve_2(str))
}

@(private="file")
solve_1 :: proc(input: string) -> int {
  waypoints := make_waypoints()

  pos := 'r'
  result := 0
  for next in input {
    result += get_distance(next, pos, waypoints)
    pos = next
  }

  return result
}

@(private="file")
solve_2 :: proc(input: string) -> int {
  waypoints := make_waypoints()

  counts := make(map[rune]int)
  for wp in input {
    counts[wp] = (counts[wp] or_else 0) + 1
  }

  ordered := []rune{'r', 'v', 'b', 'g', 'y', 'o'}

  pos := 'r'
  result := 0
  for next in ordered {
    if next not_in counts do continue

    transition := get_distance(next, pos, waypoints)
    length := (counts[next] - 1) * len(waypoints)
    result += transition + length 
    pos = next
  }

  return result 
}

make_waypoints :: proc() -> map[rune]int {
  waypoints := make(map[rune]int)
  waypoints['r'] = 0
  waypoints['o'] = 1
  waypoints['y'] = 2
  waypoints['g'] = 3
  waypoints['b'] = 4
  waypoints['v'] = 5

  return waypoints
}

get_distance :: proc(next, curr: rune, waypoints: map[rune]int) -> int {
    distance := waypoints[next] - waypoints[curr]
    if distance <= 0 {
      return distance + len(waypoints)
    }
    return distance
}

@(test)
test_solve_1 :: proc(t: ^testing.T) {
  cases := []struct{input: string, expected: int}{
    { "roygbv", 11 },
    { "obbvb",  16 },
    { "vbgyor", 30 },
    { "vvvvvv", 35 },
    { "b", 4 },
    { "rr", 12 },
  }

  for c in cases {
    testing.expect_value(t, solve_1(c.input), c.expected)
  }
}

@(test)
test_solve_2 :: proc(t: ^testing.T) {
  cases := []struct{input: string, expected: int}{
    { "vrvbvg", 33 },
    { "groovyyoyo",  55 },
    { "roygbvroygbvroygbv", 103 },
  }

  for c in cases {
    testing.expect_value(t, solve_2(c.input), c.expected)
  }
}
