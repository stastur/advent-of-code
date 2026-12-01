package main

import "core:path/filepath"
import "core:slice"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:os"

main :: proc() {
  path, path_err := filepath.join({ #directory, "day_01.input" })
  assert(path_err == nil)
  data, err := os.read_entire_file(path, context.allocator)
  assert(err == nil)

  str := string(data)
  counts := make(map[int]int)

  for line in strings.split_lines_iterator(&str) {
    n, ok := strconv.parse_int(line, 10)
    assert(ok)

    counts[n] = (counts[n] or_else 0) + 1
  }

  keys, keys_err := slice.map_keys(counts)
  assert(keys_err == nil)

  context.user_ptr = &counts
  slice.sort_by(keys, proc(a, b: int) -> bool {
    counts := cast(^map[int]int)context.user_ptr
    return counts[b] < counts[a]
  }) 

  part1 := 1
  for n in keys[:3] do part1 *= n
  fmt.printfln("Part 1: %v", part1)

  part2 := 1
  for n in keys[len(keys) - 3:] do part2 *= n
  fmt.printfln("Part 2: %v", part2)
}
