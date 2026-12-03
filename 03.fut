import "utils"

def count_grid_rotated_squares_of_size_n [h] [w] (count_rotations: bool) (arr: [h][w]bool) (n: i64) =
  let n = assert (n > 1) n
  let o = (n - 1)
  let f (y: i64) (x: i64) =
    loop s = 0
    for i < (if count_rotations then o else 1) do
      s
      + i64.bool ((x + o) < w && (y + o) < h
                  && arr[y, x + i]
                  && arr[y + i, x + o]
                  && arr[y + o, x + o - i]
                  && arr[y + o - i, x])
  in tabulate_2d (h - o) (w - o) f |> flatten |> i64.sum

def count_squares [n] f (arr: [n][n]bool) =
  i64.sum (map (f arr) (map (+ 2) (iota (n - 1))))

def parse [n] (inp: [n]char) : [][]bool =
  let count =
    reduce i64.min n
    <| map2 (\i c -> if c == '\n' then i else n) (iota n) inp
  let (get, ls) = lines inp
  in (map (\l -> map (== '#') (get l) |> sized count) ls) |> sized count

entry main [n] (inp: [n]char) =
  parse inp
  |> (count_squares (count_grid_rotated_squares_of_size_n false)
      &&& count_squares (count_grid_rotated_squares_of_size_n true))
