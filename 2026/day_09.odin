package main

import "core:testing"
import "core:path/filepath"
import "core:fmt"
import "core:strings"
import "core:os"

main :: proc() {
  path, path_err := filepath.join({ #directory, "day_09.input" })
  assert(path_err == nil)
  data, err := os.read_entire_file(path, context.allocator)
  assert(err == nil)

  str := strings.trim_space(string(data))

  fmt.printfln("Part 1: %v", solve_1(str))
  fmt.printfln("Part 2: %v", solve_2(str))
}

time_for :: proc(r: u8) -> int {
  switch r {
  case '|': return 2
  case '-': return 3
  case 'F': return 5
  case '7': return 7
  case 'L': return 11
  case 'J': return 13
  }
  return 0
}

at :: proc(grid: []u8, size: int, x, y: int) -> u8 {
  if x >= 0 && x < size && y >= 0 && y < size {
    return grid[y * size + x]
  }
  return '#'
}

contains :: proc(s: string, v: u8) -> bool {
  for c in s {
    if u8(c) == v do return true
  }
  return false
}

place_piece :: proc(grid: ^[]u8, size: int, x, y: int) -> u8 {
  l := at(grid^, size, x - 1, y)
  r := at(grid^, size, x + 1, y)
  u := at(grid^, size, x, y - 1)
  d := at(grid^, size, x, y + 1)
  c := at(grid^, size, x, y)

  if c != '.' do return c

  left_y := contains("-LF", l)
  left_n := contains("#|J7", l)
  right_y := contains("-J7", r)
  right_n := contains("#|LF", r)
  up_y := contains("|F7", u)
  up_n := contains("#-JL", u)
  down_y := contains("|LJ", d)
  down_n := contains("#-F7", d)

  if (left_y && right_y) || (up_n && down_n) do return '-'
  if (left_n && right_n) || (up_y && down_y) do return '|'
  if (left_n && up_n) || (right_y && down_y) do return 'F'
  if (left_y && up_y) || (right_n && down_n) do return 'J'
  if (up_y && right_y) || (left_n && down_n) do return 'L'
  if (up_n && right_n) || (left_y && down_y) do return '7'

  return c
}

@(private="file")
solve_1 :: proc(input: string) -> int {
  lines := strings.split_lines(input, context.temp_allocator)

  grid_size := len(lines)
  grid := make([]u8, grid_size * grid_size)
  for line, y in lines {
    for i, x in strings.trim_space(line) {
      grid[y * grid_size + x] = u8(i)
    }
  }

  for {
    placed := false
    for y in 0..<grid_size {
      for x in 0..<grid_size {
        piece := place_piece(&grid, grid_size, x, y)
        original_piece := at(grid, grid_size, x, y)
        placed |= piece != at(grid, grid_size, x, y)
        grid[y * grid_size + x] = piece
      }
    }

    if !placed do break
  }


  result := 0
  for c, i in grid {
    x := i % grid_size
    y := i / grid_size

    f := 1 + y + x * 1000
    result += time_for(c) * f
  }

  return result
}

@(private="file")
solve_2 :: proc(input: string) -> int {
  return 0
}

@(test)
test_solve_1 :: proc(t: ^testing.T) {
  cases := []struct{input: string, expected: int}{
    { `F-7
       |#|
       L-J`, 50104 },

    { `...#..
       ......
       F...F.
       L..7..
       ......
       ...#..`, 290521 },

    { `..........
       .|.F..|...
       ..|....-..
       ...L.F-..J
       L...#...-.
       .....-...|
       ..7#L..|..
       |.........
       ..||..-.-.
       ..........`, 1853455 },
  }

  for &c, i in cases {
    got := solve_1(c.input)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}
