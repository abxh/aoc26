-- Day 1, sorting by frequency

-- ==
-- script input { io.loadbytes "inputs/01.example.in" }
-- output { 186276u32 193050u32 }
-- script input { io.loadbytes "inputs/01.in" }
-- output { 76923790u32 117046800u32 }

import "utils"
import "lib/github.com/diku-dk/sorts/radix_sort"
import "lib/github.com/diku-dk/segmented/segmented"

def day1 [n] (inp: [n]u32) =
  let xs = radix_sort u32.num_bits u32.get_bit inp
  let flags = assert (n >= 2) map2 (!=) xs (rotate (-1) xs)
  let sgm_counts = segmented_scan (+) 0 flags (replicate n 1)
  let count_pairs = zip xs sgm_counts |> zip (rotate 1 flags) |> filter (.0) |> map (.1)
  let res = count_pairs |> radix_sort_int_by_key (.1) i64.num_bits i64.get_bit |> map (.0)
  in (res |> reverse |> take 3 |> u32.product, res |> take 3 |> u32.product)

def parse (inp: []char) =
  let (get, ls) = lines inp
  in map (\l ->
            let x = atoi (get l)
            in assert (x >= 0) (u32.i32 x))
         ls

entry main [n] (inp: [n]char) : (u32, u32) =
  parse inp |> day1
