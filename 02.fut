-- Day 2, counting pairwise distances around a ring

-- ==
-- entry: part1
-- input { "obbvb" } output { 16i64 }
-- input { "roygbv" } output { 11i64 }
-- input { "vbgyor" } output { 30i64 }
-- input { "vvvvvv" } output { 35i64 }
-- script input { trim (io.loadbytes "inputs/02.in") } output { 3914i64 }

-- ==
-- entry: part2
-- input { "rybryb" } output { 32i64 }
-- input { "vrvbvg" } output { 33i64 }
-- input { "groovyyoyo" } output { 55i64 }
-- input { "roygbvroygbvroygbv" } output { 103i64 }
-- script input { trim (io.loadbytes "inputs/02.in") } output { 6451i64 }

import "utils"
import "lib/github.com/diku-dk/sorts/radix_sort"

def wheel : ['z' + 1]i64 =
  replicate ('z' + 1) (-1) with ['r'] = 6
                           with ['o'] = 1
                           with ['y'] = 2
                           with ['g'] = 3
                           with ['b'] = 4
                           with ['v'] = 5

entry part1 [n] (inp: [n]char) =
  let init = if n == 0 then 0 else wheel[i64.u8 inp[0]]
  let f (a, b) =
    let (i, j) = (wheel[i64.u8 a], wheel[i64.u8 b])
    in if j > i
       then j - i
       else 6 + j - i
  in init + (zip (take (n - 1) inp) (drop 1 inp) |> map f |> i64.sum)

entry part2 [n] (inp: [n]char) =
  let sorted = radix_sort_by_key (.0) 3 i64.get_bit (map (\a -> (6 - wheel[i64.u8 a], a)) inp)
  in sorted |> map (.1) |> part1

entry main [n] (inp: [n]char) =
  trim inp |> (part1 &&& part2)
