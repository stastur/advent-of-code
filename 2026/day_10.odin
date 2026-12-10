package main

import pq "core:container/priority_queue"
import "core:slice"
import "core:testing"
import "core:path/filepath"
import "core:fmt"
import "core:strings"
import "core:os"


DIRECTIONS := [][2]int{
  {  1,  0 },
  { -1,  0 },
  {  0,  1 },
  {  0, -1 },
}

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
    take_step(region, distances, width, {x, y}, 0)
  }

  result := 0
  for s in shelters {
    result += distances[s]
  }

  return result
}

take_step :: proc(region: []u8, distances: []int, width: int, pos: [2]int, distance: int) {
  i := pos.y * width + pos.x

  if region[i] == '#' do return
  if distance >= distances[i] do return

  distances[i] = distance

  for dir in DIRECTIONS  {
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

find_steps :: proc(region: []u8, w: int, src, dst: []int) -> int {
  manh :: proc(a, b: [2]int) -> int {
    return abs(a.x - b.x) + abs(a.y - b.y)
  }

  from_vec :: proc(v: [2]int, width: int) -> int { return v.y * width + v.x }
  to_vec :: proc(index, width: int) -> [2]int { return { index % width, index / width } }

  Entry :: struct {
    index:     []int,
    distance:  int,
    heuristic: int,
  }

  q: pq.Priority_Queue(Entry)
  pq.init(
    &q,
    less = proc(a, b: Entry) -> bool {
      return a.distance + a.heuristic < b.distance + b.heuristic
    },
    swap = pq.default_swap_proc(Entry)
  )
  defer pq.destroy(&q)

  pq.push(&q, Entry{ src, 0, 0 })

  key :: proc(indexes: []int) -> string {
    return transmute(string)slice.to_bytes(indexes)
  }
  advance :: proc(indexes: []int, region: []u8, w: int, dir: [2]int) {
    for index, i in indexes {
      next_index := from_vec(to_vec(index, w) + dir, w)
      if region[next_index] == '#' do continue
      indexes[i] = next_index
    }
  }
  heuristic :: proc(at, dst: []int, w: int) -> int {
    v := 0
    for i in 0..<len(at) {
      v = max(manh(to_vec(at[i], w), to_vec(dst[i], w)), v)
    }
    return v
  }

  distances := make(map[string]int, len(region), context.temp_allocator)

  for pq.len(q) > 0 {
    curr := pq.pop(&q)

    if slice.equal(curr.index, dst) {
      break
    }

    for dir in DIRECTIONS {
      next := slice.clone(curr.index, context.temp_allocator)
      advance(next, region, w, dir)
      next_distance := curr.distance + 1
      prev_distance := distances[key(next)] or_else max(int)

      if next_distance < prev_distance {
        distances[key(next)] = next_distance
        pq.push(&q, Entry{ next, next_distance, heuristic(next, dst, w) })
      }
    }
  }

  return distances[key(dst)]
}

solve_region_p2 :: proc(region: []u8, width: int) -> int {
  robots   := make([dynamic]int, context.temp_allocator)
  shelters := make([dynamic]int, context.temp_allocator)

  for ch, i in region {
    switch ch {
    case '@': append(&robots, i)
    case 'S': append(&shelters, i)
    }
  }

  return find_steps(region, width, robots[:], shelters[:])
}

@(private="file")
solve_2 :: proc(input: string) -> int {
  input := input

  region: [dynamic]u8
  width := 0
  result := 1

  for line in strings.split_lines_iterator(&input) {
    line := strings.trim_space(line)

    if len(line) == 0 {
      result *= solve_region_p2(region[:], width)
      clear(&region)
    } else {
      width = len(line)
      append(&region, ..transmute([]u8)line)
    }
  }
  result *= solve_region_p2(region[:], width)

  return result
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


@(test)
test_solve_2 :: proc(t: ^testing.T) {
  cases := []struct{input: string, expected: int}{
    { `###################
       #@#...#@....#@....#
       #.#.#.#.###.#.#####
       #...#.#.#.#.#.#...#
       #.#####.#.#.#.#.#.#
       #....S#...#S#...#S#
       ###################`, 21 },

    { `#########################
       #@..#.#@....#@..#.#@....#
       #.###.#.#####.#.#.#####.#
       #.....#.#...#.#.#.#.#...#
       #####.#.#.###.###.#.#.###
       #....S#....S#....S#....S#
       #########################`, 16 },

    { `#########################
       #@..#...#@....#.#@......#
       #.#.#.#.#.#####.#.#.#####
       #.#...#.#.#.....#.#.....#
       #.#######.#.###.#.#####.#
       #...#...#.#...#.#.#...#.#
       #.#.#.###.###.#.#.###.#.#
       #.#....S#.....#S#...#..S#
       #########################`, 34 },
  }

  for &c, i in cases {
    got := solve_2(c.input)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}
