import "lib/github.com/diku-dk/segmented/segmented"

type char = u8
type string [n] = [n]char

def (&&&) f g = \x -> (f x, g x)

def dtoi (c: char) : i32 = i32.u8 c - '0'

def is_digit (c: char) = c >= '0' && c <= '9'

def atoi [n] (s: string [n]) : i32 =
  let (sign, s) = if n > 0 && s[0] == '-' then (-1, drop 1 s) else (1, s)
  in sign
     * (loop (acc, i) = (0, 0)
        while i < length s do
          if is_digit s[i]
          then (acc * 10 + dtoi s[i], i + 1)
          else (acc, n)).0

def is_space (c: char) : bool =
  c == ' ' || c == '\t' || c == '\n' || c == '\r'

def trim [n] (s: [n]char) : []char =
  let start =
    reduce i64.min n
    <| map2 (\i c -> if is_space c then n else i) (iota n) s
  let end =
    reduce i64.max (-1)
    <| map2 (\i c -> if is_space c then -1 else i) (iota n) s
  in if start > end then [] else s[start:end + 1]

def lines (s: []char) =
  let getter = \(i, k) -> #[unsafe] s[i:i + k]
  let flags_ = map (== '\n') (rotate (-1) s)
  let flags = if length s <= 0 then flags_ else flags_ with [0] = true
  let szs = segmented_reduce (+) 0 flags (map (const 1i64) s)
  let ofs = exscan (+) 0 szs
  let szs' = map2 (\off sz -> if s[off + sz - 1] == '\n' then sz - 1 else sz) ofs szs
  in (getter, zip2 ofs szs')

def words (s: []char) =
  let getter = \(i, k) -> #[unsafe] s[i:i + k]
  let flags_ = map is_space (rotate (-1) s)
  let flags = if length s == 0 then flags_ else flags_ with [0] = true
  let szs = segmented_reduce (+) 0 flags (map (const 1i64) s)
  let ofs = exscan (+) 0 szs
  let (ofs, szs) =
    zip ofs szs
    |> filter (\(start, _) -> !is_space s[start])
    |> map (\(off, sz) ->
              let sgm_end = off + sz - 1
              in if is_space s[sgm_end] then (off, sz - 1) else (off, sz))
    |> filter (\(_, sz) -> sz > 0)
    |> unzip
  in (getter, zip2 ofs szs)

def split (pred: u8 -> bool) (s: []u8) =
  let getter = \(i, k) -> #[unsafe] s[i:i + k]
  let positions = filter (\i -> pred s[i]) (indices s)
  let m = length positions + 1
  let ofs = map (\j -> if j == 0 then 0 else positions[j - 1] + 1) (iota m)
  let ends = map (\j -> if j == m - 1 then length s else positions[j]) (iota m)
  let szs = map2 (-) ends ofs
  in (getter, zip2 ofs szs)

def streq [n] [m] (s1: [n]char) (s2: [m]char) =
  if n != m
  then false
  else and <| map2 (==) s1 (take n s2)
