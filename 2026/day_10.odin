package main

import "core:math"
import "core:slice"
import "core:hash"
import "core:testing"
import "core:path/filepath"
import "core:fmt"
import "core:strings"
import "core:os"

main :: proc() {
  path, path_err := filepath.join({ #directory, "day_10.input" })
  assert(path_err == nil)
  data, err := os.read_entire_file(path, context.allocator)
  assert(err == nil)

  str := strings.trim_space(string(data))

  fmt.printfln("Part 1: %v", solve_1(str))
  fmt.printfln("Part 2: %v", solve_2(str))
}

solve_region :: proc(region: []u8, width: int) -> int {
  robots:   [dynamic]int
  shelters: [dynamic]int

  distances := make([]int, len(region))
  slice.fill(distances, max(int))

  for ch, i in region {
    switch ch {
    case '@': append(&robots, i)
    case 'S': append(&shelters, i)
    }
  }

  for r in robots {
    x := r % width
    y := r / width
    take_step(region, &distances, width, {x, y}, 0)
  }

  result := 0
  for s in shelters {
    result += distances[s]
  }

  return result
}

take_step :: proc(region: []u8, distances: ^[]int, width: int, pos: [2]int, distance: int) {
  i := pos.y * width + pos.x

  if region[i] == '#' do return
  if distance >= distances[i] do return

  distances[i] = distance

  dirs := [][2]int{
    {  0,  1 },
    {  0, -1 },
    {  1,  0 },
    { -1,  0 },
  }

  for dir in dirs  {
    take_step(region, distances, width, pos + dir, distance + 1)
  }

  return
}

@(private="file")
solve_1 :: proc(input: string) -> int {
  input := input

  region: [dynamic]u8
  width := 0
  result := 1

  for line in strings.split_lines_iterator(&input) {
    line := strings.trim_space(line)

    if len(line) == 0 {
      result *= solve_region(region[:], width)
      clear(&region)
    } else {
      width = len(line)
      append(&region, ..transmute([]u8)line)
    }
  }
  result *= solve_region(region[:], width)

  return result
}

@(private="file")
solve_2 :: proc(input: string) -> int {
  return 0
}

@(test)
test_solve_1 :: proc(t: ^testing.T) {
  cases := []struct{input: string, expected: int}{
    { `###################
       #@#...#@....#@....#
       #.#.#.#.###.#.#####
       #...#.#.#.#.#.#...#
       #.#####.#.#.#.#.#.#
       #....S#...#S#...#S#
       ###################`, 28 },

    { `#########################
       #@..#.#@....#@..#.#@....#
       #.###.#.#####.#.#.#####.#
       #.....#.#...#.#.#.#.#...#
       #####.#.#.###.###.#.#.###
       #....S#....S#....S#....S#
       #########################`, 36 },

    { `#########################
       #@..#...#@....#.#@......#
       #.#.#.#.#.#####.#.#.#####
       #.#...#.#.#.....#.#.....#
       #.#######.#.###.#.#####.#
       #...#...#.#...#.#.#...#.#
       #.#.#.###.###.#.#.###.#.#
       #.#....S#.....#S#...#..S#
       #########################`, 48 },
    { `###################
       #@#...#@....#@....#
       #.#.#.#.###.#.#####
       #...#.#.#.#.#.#...#
       #.#####.#.#.#.#.#.#
       #....S#...#S#...#S#
       ###################

       #########################
       #@..#.#@....#@..#.#@....#
       #.###.#.#####.#.#.#####.#
       #.....#.#...#.#.#.#.#...#
       #####.#.#.###.###.#.#.###
       #....S#....S#....S#....S#
       #########################

       #########################
       #@..#...#@....#.#@......#
       #.#.#.#.#.#####.#.#.#####
       #.#...#.#.#.....#.#.....#
       #.#######.#.###.#.#####.#
       #...#...#.#...#.#.#...#.#
       #.#.#.###.###.#.#.###.#.#
       #.#....S#.....#S#...#..S#
       #########################`, 48384 },
  }

  for &c, i in cases {
    got := solve_1(c.input)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}
