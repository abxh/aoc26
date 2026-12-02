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
    reduce i64.min i64.highest
    <| map2 (\i c -> if is_space c then i64.highest else i) (indices s) s
  let end =
    reduce i64.max i64.lowest
    <| map2 (\i c -> if is_space c then i64.lowest else i) (indices s) s
  in if start > end then [] else s[start:end + 1]

def (&&&) f g = \x -> (f x, g x)

local
module lines
  : {
      type line [p]
      val lines [n] : [n]char -> ?[p].(line [p] -> ?[m].[m]char, ?[k].[k](line [p]))
    } = {
  type line [p] = ([p](), i64, i64)

  -- Assumes last line is *not* terminated by newline.
  def lines [n] (s: [n]char) =
    ( \(_, i, k) -> #[unsafe] s[i:i + k]
    , map (\prev -> prev == '\n') (rotate (-1) s)
      |> zip (indices s)
      |> filter (.1)
      |> map (.0)
      |> (id &&& rotate 1)
      |> uncurry zip
      |> map (\(i, j) -> ([], i, if j < i then n - i else j - i - 1))
    )
}

open lines
