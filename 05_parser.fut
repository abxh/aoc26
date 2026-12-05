-- Day 5, parsing input based on monoid combinators

-- ==
-- entry: test_parse
-- script input { "[9] [*9] [1->9] [oct] [bksp]" }
-- script input { io.loadbytes "inputs/05.in" }
-- script input { io.loadbytes "inputs/05.example.in" }

import "utils"
import "lib/github.com/diku-dk/monoidal/monoidal"

-- exp ::= "[" num "]
--       | "[" "*" num "]"
--       | "[" "/" num "]"
--       | "[" num "->" num "]"
--       | "[" "oct" "]"
--       | "[" "bksp" "]"

-- exps ::= exp
--        | exp " " exps

module num = u64

type exp =
    #append num.t
  | #multiply num.t
  | #divide num.t
  | #substitute num.t num.t
  | #oct
  | #bksp

local
module M
  : {
      val parse_exp [n] : [n]char -> opt exp
      val parse_exps [n] : [n]char -> ?[m].[m]exp
    } = {
  local
  module IntParser = monoidal.nat_try num

  local
  module LiteralParser
    (L: {
      val n : i64
      val s : [n]u8
    })
    : monoid
      with o = #none | #some ()
      with i = u8 = {
    type i = u8
    type o = #none | #some ()

    type t = ([assert (L.n > 0) L.n]u8, i64)

    def ne : t = (replicate L.n 0u8, 0i64)

    def gen (c: u8) : t = (replicate L.n 0u8 with [0] = c, 1i64)

    def op ((xs, n): t) ((ys, m): t) : t =
      if n + m > L.n
      then (xs, L.n + 1)
      else ((copy xs) with [n:n + m] = ys[0:m], n + m)

    def obs ((xs, n): t) : o =
      if n == L.n && and (map2 (==) xs L.s)
      then #some ()
      else #none
  }

  local
  module ExpAppendParser = monoidal.with_obs IntParser {
    type o = opt exp

    def obs (x: IntParser.o) : o =
      match x
      case #some v -> #some (#append v)
      case #none -> #none
  }

  local
  module PrimitiveMultiyDivideParser
    : monoid
      with i = del (opt num.t)
      with o = opt exp = {
    type i = del (opt num.t)
    type o = opt exp

    type t = (opt u8, opt num.t, bool)

    def ne : t = (#none, #none, true)

    def gen (x: i) : t =
      match x
      case #E #none -> ne
      case #E (#some n) -> (#none, #some n, true)
      case #Del '*' -> (#some '*', #none, true)
      case #Del '/' -> (#some '/', #none, true)
      case _ -> (#none, #none, false)

    def op ((op1, v1, valid0): t) ((op2, v2, valid1): t) : t =
      let valid' = valid0 && valid1
      let (op, valid') =
        match (op1, op2)
        case (#some _, #some _) -> (#none, false)
        case (#some v, #none) -> (#some v, valid')
        case (#none, #some v) -> (#some v, valid')
        case (#none, #none) -> (#none, valid')
      let (v, valid') =
        match (v1, v2)
        case (#some _, #some _) -> (#none, false)
        case (#some v, #none) -> (#some v, valid')
        case (#none, #some v) -> (#some v, valid')
        case (#none, #none) -> (#none, valid')
      in (op, v, valid')

    def obs ((op, n, valid): t) : o =
      match (op, n, valid)
      case (#some '*', #some v, true) -> #some (#multiply v)
      case (#some '/', #some v, true) -> #some (#divide v)
      case _ -> #none
  }

  module ExpMultiyDivideParser = monoidal.chunk IntParser PrimitiveMultiyDivideParser {
    def del_ign _ = false
  }

  local
  module ExpMultiyDivideParserU8 = monoidal.with_gen ExpMultiyDivideParser {
    type i = u8

    def gen (c: u8) : ExpMultiyDivideParser.i =
      if c == '*' || c == '/'
      then #Del c
      else #E c
  }

  local
  module PrimitiveSubstituteParser
    : monoid
      with i = del (opt num.t)
      with o = opt exp = {
    type i = del (opt num.t)
    type o = opt exp

    type t = (opt num.t, i64, i64, opt num.t, bool)

    def ne : t = (#none, 0, 0, #none, true)

    def gen (x: i) : t =
      match x
      case #E #none -> ne
      case #E (#some n) -> (#some n, 0, 0, #none, true)
      case #Del '-' -> (#none, 1, 0, #none, true)
      case #Del '>' -> (#none, 0, 1, #none, true)
      case _ -> ne

    def op ((num00, c00, c01, num01, valid0): t) ((num10, c10, c11, num11, valid1): t) : t =
      let valid' = valid0 && valid1 && !(c01 > 0 && c10 > 0)
      let (x, y) =
        match (num00, num10)
        case (#some v0, #some v1) -> (#some v0, #some v1)
        case (#none, #some v) -> (#some v, #none)
        case (#some v, #none) -> (#some v, #none)
        case (#none, #none) -> (#none, #none)
      let (y', valid') =
        match (num01, num11)
        case (#some _, #some _) -> (#none, false)
        case (#none, #some v) -> (#some v, valid')
        case (#some v, #none) -> (#some v, valid')
        case (#none, #none) -> (#none, valid')
      let (y'', valid') =
        match (y : opt num.t, y' : opt num.t)
        case (#some _, #some _) -> (#none, false)
        case (#none, #some v) -> (#some v, valid')
        case (#some v, #none) -> (#some v, valid')
        case (#none, #none) -> (#none, valid')
      in (x, c00 + c10, c01 + c11, y'', valid')

    def obs ((num0, c0, c1, num1, valid): t) : o =
      match (num0, c0, c1, num1, valid)
      case (#some v0, 1, 1, #some v1, true) -> #some (#substitute v0 v1)
      case _ -> #none
  }

  local
  module ExpSubstituteParser = monoidal.chunk IntParser PrimitiveSubstituteParser {
    def del_ign _ = false
  }

  local
  module ExpSubstituteParserU8 = monoidal.with_gen ExpSubstituteParser {
    type i = u8

    def gen (c: u8) : ExpSubstituteParser.i =
      if c == '-' || c == '>'
      then #Del c
      else #E c
  }

  local
  module ExpOctParser = {
    local
    module L = LiteralParser {
      local def s = "oct"
      def n = length s
      def s = sized n s
    }

    module P = monoidal.with_obs L {
      type o = opt exp

      def obs (x: L.o) : o =
        match x
        case #some () -> #some #oct
        case #none -> #none
    }

    open P
  }

  local
  module ExpBkspParser = {
    local
    module L = LiteralParser {
      def n = 4i64
      def s = sized n "bksp"
    }

    module P = monoidal.with_obs L {
      type o = opt exp

      def obs (x: L.o) : o =
        match x
        case #some () -> #some #bksp
        case #none -> #none
    }

    open P
  }

  local
  module T = {type t = exp}

  local
  module E = monoidal.or T ExpAppendParser (
    monoidal.or T ExpMultiyDivideParserU8 (
      monoidal.or T ExpSubstituteParserU8 (
        monoidal.or T ExpOctParser ExpBkspParser)))

  local
  module M = monoidal.enclosed T E {
    def left = u8.i32 '['
    def right = u8.i32 ']'
  }

  def parse_exp (input: []char) : opt exp =
    M.obs (reduce M.op M.ne (map M.gen input))

  def parse_exps [n] (inp: [n]char) : ?[m].[m]exp =
    let (get, ws) = words inp
    in map (\w -> parse_exp (get w)) ws
       |> map (\v ->
                 match v
                 case #some v -> v
                 case #none -> assert false (#append 0))

  -- for testing purposes:

  local
  def parse_muldiv (s: []char) =
    let input =
      map (\c ->
             if c == '*' || c == '/'
             then #Del c
             else #E c)
          s
    let state =
      reduce ExpMultiyDivideParser.op
             ExpMultiyDivideParser.ne
             (map ExpMultiyDivideParser.gen input)
    in ExpMultiyDivideParser.obs state

  local
  def parse_substitute (s: []char) =
    let input =
      map (\c ->
             if c == '-' || c == '>'
             then #Del c
             else #E c)
          s
    let state =
      reduce ExpSubstituteParser.op
             ExpSubstituteParser.ne
             (map ExpSubstituteParser.gen input)
    in ExpSubstituteParser.obs state
}

open M

local
entry test_parse = M.parse_exps
