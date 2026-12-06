-- Day 5, part1: sequential state machine simulation
--        part2: bfs over state machine transitions, stopping when unique result is obtained or result > 9999

-- ==
-- entry: main
-- script input { io.loadbytes "inputs/05.example.in" }
-- output { 4268u64 35332647u64 }
-- script input { io.loadbytes "inputs/05.in" }
-- output { 24710u64 41211994u64 }

import "utils"
import "05_parser"
import "lib/github.com/diku-dk/sorts/radix_sort"

module num = u64

type exp =
    #append num.t
  | #multiply num.t
  | #divide num.t
  | #substitute num.t num.t
  | #oct
  | #bksp

def combination_idxs (n: i64) (base: i64) : [][n]i64 =
  let powers = exscan (*) 1 (replicate n base)
  let count = last powers * base
  in tabulate count (\i -> map (\p -> (i / p) %% base) (reverse powers))

def dedup_sort [n] (arr: [n]u64) : []u64 =
  let sorted = radix_sort_int u64.num_bits u64.get_bit arr
  let flags = map (\i -> i == 0 || sorted[i - 1] != sorted[i]) (iota n)
  in zip flags sorted |> filter (.0) |> map (.1)

def digits_to_uint [n] (s: [n]u64) : u64 =
  (loop (acc, pow) = (0, 1) for i < n do (acc + s[i] * pow, pow * 10)).0

def uint_to_digits (base: u64) (v: u64) =
  (loop (s, rv) = ([], v) while rv > 0 do (s ++ [rv %% base], rv / base)).0

def compute_presses [n] (initial: []u64) (seq: [n]exp) =
  let s =
    loop s = initial
    for ins in seq do
      match ins
      case #append v -> [v] ++ s
      case #bksp -> if length s == 0 then [] else s[1:]
      case #multiply v -> digits_to_uint s * v |> uint_to_digits 10
      case #divide v -> digits_to_uint s / v |> uint_to_digits 10
      case #oct -> digits_to_uint s |> uint_to_digits 8
      case #substitute v r ->
        if length s == 0
        then if v == 0 then [r] else []
        else #[sequential] map (\v' -> if v == v' then r else v') s
  in digits_to_uint s

def part1 [n] (inp: [n]exp) =
  let s0 = map (map (\i -> inp[i])) (combination_idxs 1 n) |> map (compute_presses [])
  let s1 = map (map (\i -> inp[i])) (combination_idxs 2 n) |> map (compute_presses [])
  let s2 = map (map (\i -> inp[i])) (combination_idxs 3 n) |> map (compute_presses [])
  let vs = dedup_sort (s0 ++ s1 ++ s2)
  in u64.sum vs

def LIM = 10000i64

def apply_button (state: u64) (button: exp) : u64 =
  compute_presses (uint_to_digits 10 state) [button]

def bfs [n] (initial: u64) (visited: *[LIM]bool) (nodes: [n]exp) : ([LIM]bool, []u64) =
  let (visited, _, results) =
    loop (visited, queue, results) = (visited, [initial], [])
    while length queue > 0 do
      let (queue', state) = (queue[0:length queue - 1], queue[length queue - 1])
      in if state >= u64.i64 LIM || visited[i64.u64 state]
         then (visited, queue', results)
         else ( visited with [i64.u64 state] = true
              , queue' ++ map (apply_button state) nodes
              , results ++ [state]
              )
  in (visited, results)

def part2 [n] (nodes: [n]exp) =
  (bfs 0 (replicate LIM false) nodes).0
  |> zip (iota LIM)
  |> filter (.1)
  |> map (.0)
  |> i64.sum
  |> u64.i64

entry main [n] (inp: [n]char) : (u64, u64) =
  parse_exps inp |> (part1 &&& part2)
