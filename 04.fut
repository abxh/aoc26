-- Day 4, counting ring matches with custom merge (reduction) operator

-- The clever idea here is padding the input with `?` so the test string length `m` divides input
-- string length `n`, then checking matches between the test string against every `m`-sized chunk
-- of input string, *transpose* the results, and checking whether `?`'s match with each other
-- alongside checking whether the test string also repeats in the input string

-- ==
-- entry: part1
-- script input { 
-- "rgbrgbrgbr\n" ++
-- "?rv\n" ++
-- "o??v???y\n" ++
-- "??bg?v??\n" ++
-- "??b?????\n" ++
-- "???\n"
-- }
-- output { 16i64 }
-- script input { io.loadbytes "inputs/04.in" } output { 8019i64 }

-- ==
-- entry: part2
-- script input {
-- "rro??\n" ++
-- "?g\n" ++
-- "?g???\n" ++
-- "??r?????\n" ++
-- "??g?\n" ++
-- "??\n" ++
-- "yy?v?o\n" ++
-- "???v\n" ++
-- "b?g??\n" ++
-- "?y??v?or\n" ++
-- "????r?o\n" ++
-- "??\n" ++
-- "?????\n" ++
-- "?r??v?r\n"
-- }
-- output { 16i64 }
-- script input { io.loadbytes "inputs/04.in" } output { 1561i64 }

import "utils"

type token = #some char | #blank | #invalid

def check_ring' [n] [m] (s: [m]token) (inp: [n]token) : bool =
  let inp = sized ((n / m) * m) inp |> unflatten
  let merge a b =
    match (a, b)
    case (#some c, #some c') -> if c == c' then #some c else #invalid
    case (#blank, #some c') -> #some c'
    case (#some c, #blank) -> #some c
    case (#blank, #blank) -> #blank
    case (#invalid, _) -> #invalid
    case (_, #invalid) -> #invalid
  in ((map (map2 merge s) inp)) |> transpose |> map (reduce_comm merge #blank)
     |> map (!= #invalid)
     |> reduce (&&) true

def check_ring [m] [n] (s: [m]char) (inp: [n]char) : bool =
  let f c =
    if or [c == 'r', c == 'o', c == 'y', c == 'g', c == 'b', c == 'v']
    then #some c
    else if c == '?' then #blank else #invalid
  let padding = if n %% m == 0 then 0 else m - n %% m
  let inp = inp ++ replicate padding '?'
  in check_ring' (map f s) (map f inp)

entry part1 (inp: []char) : i64 =
  let (get, ls) = lines inp
  let f s c = c == length s || check_ring (replicate c '?') s
  in map (\l -> iterate_until (f (get l)) (+ 1) 1) ls |> i64.sum

entry part2 (inp: []char) : i64 =
  let s = filter (!= '\n') inp
  let f s c = c == length s || check_ring (replicate c '?') s
  in iterate_until (f s) (+ 1) 1

entry main [n] (inp: [n]char) : (i64, i64) =
  inp |> (part1 &&& part2)
