import "utils"

type token = #some char | #blank | #invalid

def count_min_ring' [n] [m] (s: [m]token) (inp: [n]token) : bool =
  let inp = sized ((n / m) * m) inp |> unflatten
  let merge a b =
    match (a, b)
    case (#some c, #some c') -> if c == c' then #some c else #invalid
    case (#blank, #some c') -> #some c'
    case (#blank, #blank) -> #blank
    case (#some c, #blank) -> #some c
    case (#invalid, _) -> #invalid
    case (_, #invalid) -> #invalid
  in ((map (map2 merge s) inp)) |> transpose |> map (reduce_comm merge #blank)
     |> map (!= #invalid)
     |> reduce (&&) true

def count_min_ring [m] [n] (s: [m]char) (inp: [n]char) : bool =
  let f c =
    if or [c == 'r', c == 'o', c == 'y', c == 'g', c == 'b', c == 'v']
    then #some c
    else if c == '?' then #blank else #invalid
  let padding = if n %% m == 0 then 0 else m - n %% m
  let inp = inp ++ replicate padding '?'
  in count_min_ring' (map f s) (map f inp)

def part1 (inp: []char) : i64 =
  let (get, ls) = lines inp
  let f s c = c == length s || count_min_ring s[:c] s
  in map (\l -> iterate_until (f (get l)) (+ 1) 1) ls |> i64.sum

def part2 (inp: []char) : i64 =
  let s = filter (!= '\n') inp
  let f s c = c == length s || count_min_ring s[:c] s
  in iterate_until (f s) (+ 1) 1

entry main [n] (inp: [n]char) : (i64, i64) =
  trim inp |> (part1 &&& part2)
