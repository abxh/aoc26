-- Day 7 parser

-- ==
-- entry: test_parse
-- script input {
-- "A is at 10606,13707\n" ++
-- "B is +17,-161 from A\n" ++
-- "C is -91,+60 from D\n" ++
-- "E is at 10379,13888\n" ++
-- "G is +0,-0 from H\n" ++
-- "SHOVEL is between F and C\n" ++
-- "F is at 9960,13817\n" ++
-- "D is between E and B\n"
-- }
-- script input { io.loadbytes "inputs/07.in" }

import "utils"

import "lib/github.com/diku-dk/monoidal/monoidal"

type name = u32

def encode_name [n] (str: [n]u8) : u32 =
  loop v = 0u32
  for i < (assert (n <= 6) n) do
    let c = str[i]
    in v | (u32.u8 ((assert ('A' <= c && c <= 'Z') c) - 'A') << (5u32 * u32.i64 i))

type exp =
    #pos name (i64, i64)
  | #rel name (i64, i64) name
  | #mid name name name

module M
  : {
      val parse [n] : (inp: [n]u8) -> []exp
    } = {
  module num_parser = monoidal.input_filter (monoidal.int_try i64) {
    def pred (c: u8) = c != '+'
  }

  module pair_parser = monoidal.delim_prod num_parser num_parser

  module P = monoidal.with_gen pair_parser {
    type i = u8
    def gen (c: u8) : pair_parser.i = if c == ',' then #Del c else #E c
  }

  def parse (inp: []char) =
    let (get, ls) = lines inp
    let exps =
      map (\l ->
             let l = #[trace] get l
             let (get_ws, ws) = (split (== ' ') l)
             let w1 = get_ws ws[1]
             let w2 = assert (w1 `streq` "is") (get_ws ws[2])
             in match (w2 `streq` "at", w2 `streq` "between")
                case (true, true) -> assert false (#pos u32.highest (0, 0))
                case (true, false) ->
                  (match (P.obs (reduce P.op P.ne (map P.gen (get_ws ws[3]))))
                   case #some (#some v0, #some v1) -> #pos (encode_name (get_ws ws[0])) (v0, v1)
                   case _ -> assert false (#pos 0 (0, 0)))
                case (false, true) ->
                  (if (get_ws ws[4] `streq` "and")
                   then #mid (encode_name (get_ws ws[0]))
                             (encode_name (get_ws ws[3]))
                             (encode_name (get_ws ws[5]))
                   else assert false (#pos 0 (0, 0)))
                case (false, false) ->
                  (match ( P.obs (reduce P.op P.ne (map P.gen (get_ws ws[2])))
                         , get_ws ws[3] `streq` "from"
                         )
                   case (#some (#some v0, #some v1), true) ->
                     #rel (encode_name (get_ws ws[0]))
                          (v0, v1)
                          (encode_name (get_ws ws[4]))
                   case _ -> assert false (#pos 0 (0, 0)))
                : exp)
          ls
    in exps
}

open M

entry test_parse = parse
