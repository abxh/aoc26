-- Day 7, sequential constraint solving

-- note: part1 can be solved through recursion. part2 really sucks, and simultaneous equations need to be solved.

-- ==
-- entry: test_part1
-- script input {
-- "A is at 10606,13707\n" ++
-- "B is +17,-161 from A\n" ++
-- "C is -91,+60 from D\n" ++
-- "E is at 10379,13888\n" ++
-- "G is +0,-0 from H\n" ++
-- "SHOVEL is between F and C\n" ++
-- "F is at 9960,13817\n" ++
-- "D is between E and B\n"
-- } output { 10185i64 13797i64 }

-- ==
-- entry: main
-- script input { io.loadbytes "inputs/07.in" }
-- output { 13594i64 15978i64 10536i64 10339i64 }

import "07_parser"
import "utils"

import "lib/github.com/diku-dk/sorts/radix_sort"
import "lib/github.com/diku-dk/segmented/segmented"

def to_sparse_equations (exps: []exp) =
  let sz e =
    match e
    case #pos _ _ -> 1
    case #rel _ _ _ -> 2
    case #mid _ _ _ -> 3
  let con e =
    match e
    case #pos _ v -> v
    case #rel _ o _ -> o
    case #mid _ _ _ -> (0, 0)
  let get e i: (u32, i64) =
    match e
    case #pos dst _ -> (dst, 1i64)
    case #rel dst _ src ->
      if i == 0 then (dst, 1i64) else (src, -1i64)
    case #mid dst src0 src1 ->
      if i == 0
      then (dst, 2i64)
      else if i == 1
      then (src0, -1i64)
      else (src1, -1i64)
  let sizes = exps |> map sz
  let cnts = [0] ++ scan (+) 0 sizes
  let cons = exps |> map con
  let (cols, coeffs) = exps |> expand sz get |> unzip
  in (cnts, zip cols coeffs, cons)

def find_name_index [n] (names: [n]u32) (name: u32) : i64 =
  let (lo, _) =
    loop (lo, hi) = (0, n)
    while lo < hi do
      let mid = (lo + hi) / 2
      in if names[mid] < name
         then (mid + 1, hi)
         else (lo, mid)
  in lo

def unique_u32 [n] (xs: [n]u32) : []u32 =
  let keep = map2 (\i x -> i == 0 || x != xs[i - 1]) (iota n) xs
  in zip keep xs |> filter (.0) |> map (.1)

def day7 (name: []u8) (inp: []u8) : (i64, i64) =
  let exps = parse inp
  let (cnts, eqs, cons) = to_sparse_equations exps
  let names_sorted = eqs |> map (.0) |> radix_sort u32.num_bits u32.get_bit
  let names = unique_u32 names_sorted
  let pos_of n = find_name_index names n
  let eq_cols = eqs |> map (\(n, c) -> (pos_of n, c))
  let solve_coordinate (coord: i64) =
    -- create dense equation matrix:
    let m = length cons
    let n = length names
    let mat =
      loop mat = replicate m (replicate n 0f64)
      for row < m do
        let off = cnts[row]
        let cnt = cnts[row + 1] - off
        let line =
          loop line = copy mat[row]
          for k < cnt do
            let (col, coeff) = eq_cols[off + k]
            in line with [col] = f64.i64 coeff
        in mat with [row] = line
    let rhs = map (\c -> f64.i64 (if coord == 0 then c.0 else c.1)) cons
    -- perform forward gaussian elimination:
    let (mat, rhs, pivots, rank) =
      loop (mat, rhs, pivots, rank) = (mat, rhs, replicate n (-1), 0)
      for k < n do
        if rank < m
        then let pivot_row =
               loop pivot_row = -1
               for r < m do
                 if r >= rank && pivot_row == -1 && mat[r, k] != 0f64
                 then r
                 else pivot_row
             in if pivot_row >= 0
                then let row_pivot = copy mat[rank]
                     let row_pivot_value = copy mat[pivot_row]
                     let mat = mat with [rank] = row_pivot_value with [pivot_row] = row_pivot
                     let rhs_pivot = rhs[rank]
                     let rhs_pivot_value = rhs[pivot_row]
                     let rhs = rhs with [rank] = rhs_pivot_value with [pivot_row] = rhs_pivot
                     let pivot_value = mat[rank, k]
                     let (mat, rhs) =
                       loop (mat, rhs) = (mat, rhs)
                       for r < m do
                         if r > rank && mat[r, k] != 0f64
                         then let factor = mat[r, k] / pivot_value
                              let line =
                                loop line = copy mat[r]
                                for j < n do
                                  if j >= k
                                  then line with [j] = line[j] - factor * mat[rank, j]
                                  else line
                              let rhs_r = rhs[r] - factor * rhs[rank]
                              in ( mat with [r] = (line with [k] = 0f64)
                                 , rhs with [r] = rhs_r
                                 )
                         else (mat, rhs)
                     let pivots = pivots with [rank] = k
                     in (mat, rhs, pivots, rank + 1)
                else (mat, rhs, pivots, rank)
        else (mat, rhs, pivots, rank)
    -- retrieve back-substition:
    let vals = replicate n 0i64
    let (vals, known) =
      loop (vals, known) = (vals, replicate n false)
      for ii < rank do
        let i = rank - 1 - ii
        let k = pivots[i]
        in if k >= 0 && mat[i, k] != 0f64
           then let sum_known =
                  loop sum = 0f64
                  for j < n do
                    if j > k && known[j]
                    then sum + mat[i, j] * f64.i64 vals[j]
                    else sum
                let value = i64.f64 ((rhs[i] - sum_known) / mat[i, k])
                in (vals with [k] = value, known with [k] = true)
           else (vals, known)
    in (vals, known)
  let (xs, xknown) = solve_coordinate 0
  let (ys, yknown) = solve_coordinate 1
  let target = encode_name name
  let target_idx = pos_of target
  in assert (xknown[target_idx] && yknown[target_idx])
     (xs[target_idx], ys[target_idx])

entry test_part1 = day7 "SHOVEL"

entry test_part2 = day7 "X"

entry main (inp: []u8) =
  let ((x1, y1), (x2, y2)) = inp |> (test_part1 &&& test_part2)
  in (x1, y1, x2, y2)
