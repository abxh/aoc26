import "lib/github.com/diku-dk/segmented/segmented"

type char = u8
type string [n] = [n]char

def dtoi (c: u8) : i32 = i32.u8 c - '0'

def is_digit (c: u8) = c >= '0' && c <= '9'

def atoi [n] (s: string [n]) : i32 =
  let (sign, s) = if n > 0 && s[0] == '-' then (-1, drop 1 s) else (1, s)
  in sign
     * (loop (acc, i) = (0, 0)
        while i < length s do
          if is_digit s[i]
          then (acc * 10 + dtoi s[i], i + 1)
          else (acc, n)).0

def is_space (c: u8) : bool =
  c == ' ' || c == '\t' || c == '\n' || c == '\r'

def trim [n] (s: [n]u8) : []u8 =
  let start =
    reduce i64.min n
    <| map2 (\i c -> if is_space c then n else i) (iota n) s
  let end =
    reduce i64.max (-1) 
    <| map2 (\i c -> if is_space c then -1 else i) (iota n) s
  in if start > end then [] else s[start:end + 1]

def (&&&) f g = \x -> (f x, g x)

local
module lines
  : {
      type line [p]
      val lines [n] : [n]char -> ?[p].(line [p] -> ?[m].[m]char, ?[k].[k](line [p]))
    } = {
  type line [p] = ([p](), i64, i64)

  def lines [n] (s: [n]char) =
    let getter = \(_, i, k) -> #[unsafe] s[i:i + k]
    let flags_ = map (\c -> c == '\n') (rotate (-1) s)
    let flags = if n <= 0 then flags_ else flags_ with [0] = true
    let szs = segmented_reduce (+) 0 flags (replicate n 1i64)
    let ofs = exscan (+) 0 szs
    let szs' = map2 (\off sz -> if s[off + sz - 1] == '\n' then sz - 1 else sz) ofs szs
    in (getter, zip3 (map (const []) szs) ofs szs')
}

open lines
