-- Day 3, counting grid squares using a stencil

-- ==
-- entry: part1
-- script input { parse (io.loadbytes "inputs/03.in") } output { 270i64 }

-- ==
-- entry: part2
-- script input { parse (io.loadbytes "inputs/03.in") } output { 821i64 }

import "utils"

def count_rotated_grid_squares_of_size_n [h] [w] (count_rotations: bool) (arr: [h][w]bool) (n: i64) =
  let n = assert (n > 1) n
  let o = (n - 1)
  let f (y: i64) (x: i64) =
    let g i =
      (x + o) < w && (y + o) < h
      && arr[y, x + i]
      && arr[y + i, x + o]
      && arr[y + o, x + o - i]
      && arr[y + o - i, x]
    in tabulate (if count_rotations then o else 1) g |> map i64.bool |> i64.sum
  in tabulate_2d (h - o) (w - o) f |> flatten |> i64.sum

def count_squares [n] f (arr: [n][n]bool) =
  i64.sum (map (f arr) (map (+ 2) (iota (n - 1))))

entry parse [n] (inp: [n]char) : [][]bool =
  let count =
    reduce i64.min n
    <| map2 (\i c -> if c == '\n' then i else n) (iota n) inp
  let (get, ls) = lines inp
  in (map (\l -> map (== '#') (get l) |> sized count) ls) |> sized count

entry part1 = count_rotated_grid_squares_of_size_n false |> count_squares

entry part2 = count_rotated_grid_squares_of_size_n true |> count_squares

entry main [n] (inp: [n]char) =
  parse inp |> (part1 &&& part2)

-- ==
-- entry: part1
-- script input { parse (
-- "#...#\n" ++
-- ".....\n" ++
-- ".....\n" ++
-- ".....\n" ++
-- "#...#\n")
-- }
-- output { 1i64 }
-- script input { parse (
-- ".#..#\n" ++
-- ".....\n" ++
-- ".....\n" ++
-- ".#..#\n" ++
-- ".....\n")
-- }
-- output { 1i64 }
-- script input { parse (
-- ".....\n" ++
-- ".....\n" ++
-- ".##..\n" ++
-- ".##..\n" ++
-- ".....\n")
-- }
-- output { 1i64 }
-- script input { parse (
-- "#.###\n" ++
-- ".##.#\n" ++
-- "##.##\n" ++
-- ".#.#.\n" ++
-- ".##.#\n")
-- }
-- output { 1i64 }
-- script input { parse (
-- "#..#\n" ++
-- ".##.\n" ++
-- ".##.\n" ++
-- "#..#\n")
-- }
-- output { 2i64 }
-- script input { parse (
-- "#...#\n" ++
-- ".....\n" ++
-- "..#.#\n" ++
-- ".....\n" ++
-- "#.#.#\n")
-- }
-- output { 2i64 }
-- script input { parse (
-- "#...#..\n" ++
-- ".......\n" ++
-- "..#...#\n" ++
-- ".......\n" ++
-- "#...#..\n" ++
-- ".......\n" ++
-- "..#...#\n")
-- }
-- output { 2i64 }
-- script input { parse (
-- ".##..\n" ++
-- ".##.#\n" ++
-- ".....\n" ++
-- "#.##.\n" ++
-- "..##.\n")
-- }
-- output { 2i64 }
-- script input { parse (
-- "#.#.#\n" ++
-- ".....\n" ++
-- "#.#.#\n" ++
-- ".....\n" ++
-- "#.#.#\n")
-- }
-- output { 5i64 }
-- script input { parse (
-- "#####\n" ++
-- "#####\n" ++
-- "#####\n" ++
-- "#####\n" ++
-- "#####\n")
-- }
-- output { 30i64 }

-- ==
-- entry: part2
-- script input { parse (
-- "#...#\n" ++
-- ".....\n" ++
-- ".....\n" ++
-- ".....\n" ++
-- "#...#\n")
-- }
-- output { 1i64 }
-- script input { parse (
-- ".#...\n" ++
-- "....#\n" ++
-- ".....\n" ++
-- "#....\n" ++
-- "...#.\n")
-- }
-- output { 1i64 }
-- script input { parse (
-- "..#..\n" ++
-- ".....\n" ++
-- "#...#\n" ++
-- ".....\n" ++
-- "..#..\n")
-- }
-- output { 1i64 }
-- script input { parse (
-- "....#..\n" ++
-- ".......\n" ++
-- "#......\n" ++
-- ".......\n" ++
-- "......#\n" ++
-- ".......\n" ++
-- "..#....\n")
-- }
-- output { 1i64 }
-- script input { parse (
-- "#..#..#\n" ++
-- ".......\n" ++
-- ".......\n" ++
-- "#..#..#\n" ++
-- ".......\n" ++
-- ".......\n" ++
-- "#..#..#\n")
-- }
-- output { 6i64 }
-- script input { parse (
-- "..#....\n" ++
-- "....#..\n" ++
-- ".#....#\n" ++
-- "...#...\n" ++
-- "#....#.\n" ++
-- "..#....\n" ++
-- "....#..\n")
-- }
-- output { 6i64 }
-- script input { parse (
-- "#.###\n" ++
-- ".##.#\n" ++
-- "##.##\n" ++
-- ".#.#.\n" ++
-- ".##.#\n")
-- }
-- output { 5i64 }
-- script input { parse (
-- "#######\n" ++
-- "#######\n" ++
-- "#######\n" ++
-- "#######\n" ++
-- "#######\n" ++
-- "#######\n" ++
-- "#######\n")
-- }
-- output { 196i64 }
