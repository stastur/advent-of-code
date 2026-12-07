package main

import "core:math/linalg"
import "core:math"
import "core:slice"
import "core:strconv"
import "core:testing"
import "core:path/filepath"
import "core:fmt"
import "core:strings"
import "core:os"

MAX_NODES :: 4096
MAX_CONNECTIONS :: 4

main :: proc() {
  path, path_err := filepath.join({ #directory, "day_06.input" })
  assert(path_err == nil)
  data, err := os.read_entire_file(path, context.allocator)
  assert(err == nil)

  str := strings.trim_space(string(data))

  fmt.printfln("Part 1: %v", solve_1(str))
  fmt.printfln("Part 2: %v", solve_2(str, {{47,30}, {29,59}, {56,35}}, 2026))
}

Connections_Map :: map[int][dynamic; MAX_CONNECTIONS]int

make_connections_map :: proc(input: string) -> Connections_Map {
  input := input
  cmap := make(map[int][dynamic; MAX_CONNECTIONS]int, MAX_NODES)

  for line in strings.split_lines_iterator(&input) {
    conn := strings.trim_space(line)

    src := -1
    for node in strings.split_multi_iterate(&conn, { "-", "," }) {
      dst, ok := strconv.parse_int(node, 10)
      assert(ok)

      if src == -1 {
        src = dst
        continue
      }

      if src not_in cmap do cmap[src] = {}
      if dst not_in cmap do cmap[dst] = {}

      src_list := &cmap[src]
      dst_list := &cmap[dst]
      if !slice.contains(src_list[:], dst) do append(src_list, dst)
      if !slice.contains(dst_list[:], src) do append(dst_list, src)
    }
  }

  return cmap
}


@(private="file")
solve_1 :: proc(input: string) -> int {
  cmap := make_connections_map(input)

  count_connections :: proc(node: int, cmap: Connections_Map) -> (count: int) {
    for c in cmap[node] do count += int(c in cmap)
    return
  }

  remove_list: [dynamic; MAX_NODES]int
  for len(cmap) > 1 {
    for n in cmap {
      if count_connections(n, cmap) < 4 {
        append(&remove_list, n)
      }
    }

    for i in remove_list do delete_key(&cmap, i)
    clear(&remove_list)
  }

  for n in cmap do return n

  return 0
}

@(private="file")
solve_2 :: proc(input: string, points: [3][2]int, target: int) -> [2]int {
  cmap := make_connections_map(input)
  grid_size := cast(int)math.sqrt(cast(f32)len(cmap))
  grid := make([dynamic]int, 0, grid_size * grid_size)

  corners: [dynamic; 4]int
  for k, v in cmap {
    if len(v) == 2 do append(&corners, k)
  }

  visited := make(map[int]bool, grid_size * grid_size)

  start_corner := corners[0]
  visited[start_corner] = true
  append(&grid, start_corner)

  next := cmap[start_corner][0]

  for {
    curr := next
    visited[curr] = true
    append(&grid, curr)

    for c in cmap[curr] {
      if c not_in visited && len(cmap[c]) < 4 {
        next = c
        break
      }
    }

    is_corner := len(cmap[curr]) == 2
    if is_corner do break
  }

  for y in 0..<grid_size {
    for x in 0..<grid_size {
      n := grid[y * grid_size + x]
      for c in cmap[n] {
        if c not_in visited {
          visited[c] = true
          append(&grid, c)
          break
        }
      }
    }
  }

  get_coords :: proc(grid: []int, size: int, n: int) -> [2]int {
    i, ok := slice.linear_search(grid[:], n)
    assert(ok)

    return { i % size, i / size }
  }

  p1 := get_coords(grid[:], grid_size, 1)
  p2 := get_coords(grid[:], grid_size, 2)
  p3 := get_coords(grid[:], grid_size, 3)
  pTarget := get_coords(grid[:], grid_size, target)

  initial := matrix[3, 3]int{
      p1.x, p2.x, p3.x,
      p1.y, p2.y, p3.y,
      1,    1,    1,
  }
	final := matrix[3, 3]int{
		points[0].x, points[1].x, points[2].x,
		points[0].y, points[1].y, points[2].y,
		1,           1,           1,
	}

  result := final * linalg.adjugate(initial) * [3]int{pTarget.x, pTarget.y, 1}
  result /= linalg.determinant(initial)

  return result.xy
}

@(test)
test_solve_1 :: proc(t: ^testing.T) {
  cases := []struct{input: string, expected: int}{
    {`7-8
      6-9,8
      1-4,6
      5-7,6,2
      9-2,4
      3-1
      8-3`, 6},
  }

  for &c, i in cases {
    got := solve_1(c.input)
    testing.expectf(t, got == c.expected, "case %d: got %d, want %d", i, got, c.expected)
  }
}

@(test)
test_solve_2 :: proc(t: ^testing.T) {
  input := `7-8
            6-9,8
            1-4,6
            5-7,6,2
            9-2,4
            3-1
            8-3`

  got := solve_2(input, { {11,20}, {10,22}, {12,20} }, 7)
  expected := [2]int{ 12, 22 }
  testing.expectf(t, got == expected, "got %d, want %d", got, expected)
}
