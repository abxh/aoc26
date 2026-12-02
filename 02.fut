import "utils"
import "lib/github.com/diku-dk/sorts/radix_sort"

def wheel : ['z' + 1]i64 =
  replicate ('z' + 1) (-1) with ['r'] = 0
                           with ['o'] = 1
                           with ['y'] = 2
                           with ['g'] = 3
                           with ['b'] = 4
                           with ['v'] = 5

def wheel_alt = copy wheel with ['r'] = 6

def part1 [n] (inp: [n]char) =
  let init = if inp[0] == 'r' then 6 else wheel[i64.u8 inp[0]]
  let f (a, b) =
    let (i, j) = (wheel[i64.u8 a], wheel[i64.u8 b])
    in if j > i
       then j - i
       else 6 + j - i
  in init + (zip (take (n - 1) inp) (drop 1 inp) |> map f |> i64.sum)

def part2 [n] (inp: [n]char) =
  let sorted = radix_sort_by_key (.0) 3 i64.get_bit (map (\a -> (6 - wheel_alt[i64.u8 a], a)) inp)
  in sorted |> map (.1) |> part1

entry main [n] (inp: [n]char) =
  trim inp |> (part1 &&& part2)
