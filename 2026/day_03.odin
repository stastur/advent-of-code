package main

import "core:testing"
import "core:path/filepath"
import "core:slice"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:os"


main :: proc() {
  path, path_err := filepath.join({ #directory, "day_03.input" })
  assert(path_err == nil)
  data, err := os.read_entire_file(path, context.allocator)
  assert(err == nil)

  str := strings.trim_space(string(data))

  grid: [dynamic]string
  for line in strings.split_lines_iterator(&str) do append(&grid, line)

  fmt.printfln("Part 1: %v", solve_1(grid[:]))
  fmt.printfln("Part 2: %v", solve_2(grid[:]))
}

@(private="file")
solve_1 :: proc(grid: []string) -> int {
  grid_w := len(grid[0])
  grid_h := len(grid)

  result := 0

  for y in 0..<grid_h {
    for x in 0..<grid_w - 1 {
      if grid[y][x] == '#' {
        for size in 1..=grid_w - x {
          result += int(is_square(grid, x, y, size))
        }
      }
    }
  }

  return result
}

is_square :: proc(grid: []string, x, y: int, size: int) -> bool {
  grid_h := len(grid)
  grid_w := len(grid[0])

  if y + size >= grid_h || x + size >= grid_w {
    return false
  }

  is_top_side := grid[y][x] == '#' && grid[y][x + size] == '#'
  is_bot_side := grid[y + size][x] == '#' && grid[y + size][x + size] == '#'

  return is_top_side && is_bot_side
}

is_square_rotated :: proc(grid: []string, x, y: int, dx, dy: int) -> bool {
  grid_h := len(grid)
  grid_w := len(grid[0])

  deltas := [][2]int{
    {  dx,  dy },
    { -dy,  dx },
    { -dx, -dy },
  }
  
  cx := x
  cy := y
  for delta in deltas {
    cx += delta.x
    cy += delta.y

    in_bounds := 0 <= cx && cx < grid_w && 0 <= cy && cy < grid_h

    if !in_bounds || grid[cy][cx] != '#' {
      return false
    }
  }

  return true
}

@(private="file")
solve_2 :: proc(grid: []string) -> int {
  grid_w := len(grid[0])
  grid_h := len(grid)

  result := 0

  for y in 0..<grid_h - 1 {
    for x in 0..<grid_w - 1 {
      if grid[y][x] == '#' {
        for dx in 1..=grid_w - x {
          for dy in 0..=grid_h - y {
            result += int(is_square_rotated(grid, x, y, dx, dy))
          }
        }
      }
    }
  }

  return result
}

@(test)
test_solve_1 :: proc(t: ^testing.T) {
  cases := []struct{input: []string, expected: int}{
    {{
        "#...#",
        ".....",
        ".....",
        ".....",
        "#...#",
    }, 1},
    {{
        ".#..#",
        ".....",
        ".....",
        ".#..#",
        ".....",
    }, 1},
    {{
        ".....",
        ".....",
        ".##..",
        ".##..",
        ".....",
    }, 1},
    {{
        "#.###",
        ".##.#",
        "##.##",
        ".#.#.",
        ".##.#",
    }, 1},

    {{
        "#..#",
        ".##.",
        ".##.",
        "#..#",
    }, 2},
    {{
        "#...#",
        ".....",
        "..#.#",
        ".....",
        "#.#.#",
    }, 2},
    {{
        "#...#..",
        ".......",
        "..#...#",
        ".......",
        "#...#..",
        ".......",
        "..#...#",
    }, 2},
    {{
        ".##..",
        ".##.#",
        ".....",
        "#.##.",
        "..##.",
    }, 2},

    {{
        "#.#.#",
        ".....",
        "#.#.#",
        ".....",
        "#.#.#",
    }, 5},

    {{
        "#####",
        "#####",
        "#####",
        "#####",
        "#####",
    }, 30},
  }

  for c, i in cases {
    got := solve_1(c.input)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}

@(test)
test_solve_2 :: proc(t: ^testing.T) {
  cases := []struct{input: []string, expected: int}{
   {{
        "#...#",
        ".....",
        ".....",
        ".....",
        "#...#",
    }, 1},
    {{
        ".#...",
        "....#",
        ".....",
        "#....",
        "...#.",
    }, 1},
    {{
        "..#..",
        ".....",
        "#...#",
        ".....",
        "..#..",
    }, 1},
    {{
        "....#..",
        ".......",
        "#......",
        ".......",
        "......#",
        ".......",
        "..#....",
    }, 1},
    {{
        "#..#..#",
        ".......",
        ".......",
        "#..#..#",
        ".......",
        ".......",
        "#..#..#",
    }, 6},
    {{
        "..#....",
        "....#..",
        ".#....#",
        "...#...",
        "#....#.",
        "..#....",
        "....#..",
    }, 6},
    {{
        "#.###",
        ".##.#",
        "##.##",
        ".#.#.",
        ".##.#",
    }, 5},
    {{
        "#######",
        "#######",
        "#######",
        "#######",
        "#######",
        "#######",
        "#######",
    }, 196},
  }

  for c, i in cases {
    got := solve_2(c.input)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}
