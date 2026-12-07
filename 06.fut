-- Day 6, more graph algoritms (bfs) and very tedious sequential code

-- ==
-- entry: main
-- script input { io.loadbytes "inputs/06.in" }
-- output { 1365i64 35i64 51i64 }

-- ==
-- entry: test_part1
-- script input { io.loadbytes "inputs/06.example.in" }
-- output { 6i64 }

import "utils"
import "lib/github.com/diku-dk/sorts/radix_sort"

def matmul [n] [m] [p] (A: [n][m]i64) (B: [m][p]i64) : [n][p]i64 =
  map (\A_row -> map (\B_col -> reduce (+) 0 (map2 (*) A_row B_col)) (transpose B)) A

def get_neighbours [n] (id0: i64) (adj: [n][n]i64) : []i64 =
  zip (iota n) adj[id0] |> filter ((.1) >-> (> 0)) |> map (.0)

def bfs_distances [n] (id0: i64) (adj: [n][n]i64) : [n]i64 =
  let (_, _, distances) =
    loop (visited, queue, distances) = (replicate n false, [(id0, 0)], replicate n i64.highest)
    while length queue > 0 do
      let (queue', (id1', d1)) = (queue[1:], queue[0])
      in if visited[id1']
         then (visited, queue', distances)
         else ( visited with [id1'] = true
              , queue' ++ (get_neighbours id1' adj |> map (\id -> (id, d1 + 1)))
              , distances with [id1'] = d1
              )
  in distances

def get_adj_mat [n] (inp: [](i64, [n]bool)) : [n][n]i64 =
  let (src, dests) = unzip inp
  let inds = map (\i -> map (\j -> (src[i], if dests[i, j] then j else -1)) (iota n)) (indices src) |> flatten
  let mat = scatter_2d (tabulate_2d n n (const (const 0i64))) inds (map (const 1) inds)
  in map2 (map2 i64.max) mat (transpose mat)

def part1 [n] (inp: [](i64, [n]bool)) =
  let mat = get_adj_mat inp
  let corners = map i64.sum mat |> zip (indices mat) |> filter ((.1) >-> (== 2)) |> map (.0)
  let corners = assert (length corners == 4) corners
  let d0 = bfs_distances corners[0] mat
  let d1 = bfs_distances corners[1] mat
  let d2 = bfs_distances corners[2] mat
  let d3 = bfs_distances corners[3] mat
  let maxbfs = map4 (\a b c d -> a `i64.max` b `i64.max` c `i64.max` d) d0 d1 d2 d3
  let radius = i64.minimum maxbfs
  in zip (iota n) maxbfs
     |> filter ((.1) >-> (== radius))
     |> map (.0)
     |> head

def argmax_op (vx, ix) (vy, iy) : (i64, i64) =
  if vx > vy || (vx == vy && ix < iy)
  then (vx, ix)
  else (vy, iy)

def transform_matrices : [8][2][2]i64 =
  [ [ [1, 0]
    , [0, 1]
    ]
  , [ [0, -1]
    , [1, 0]
    ]
  , [ [-1, 0]
    , [0, -1]
    ]
  , [ [0, 1]
    , [-1, 0]
    ]
  , [ [-1, 0]
    , [0, 1]
    ]
  , [ [1, 0]
    , [0, -1]
    ]
  , [ [0, 1]
    , [1, 0]
    ]
  , [ [0, -1]
    , [-1, 0]
    ]
  ]

entry part2 [n] (inp: [](i64, [n]bool)) =
  let mat = get_adj_mat inp
  let corners =
    map i64.sum mat
    |> zip (indices mat)
    |> filter ((.1) >-> (== 2))
    |> map (.0)
  let corners = assert (length corners == 4) corners
  let distsA = bfs_distances corners[0] mat
  let other = filter (\i -> distsA[corners[i]] > 0) (iota 4) |> filter (\i -> i != 0)
  let idx =
    other
    |> map (\i -> (distsA[corners[i]], corners[i]))
    |> reduce (\a b -> if a.0 < b.0 then a else b)
              (i64.highest, -1)
  let cornerB = idx.1
  let side = idx.0
  let distsB = bfs_distances cornerB mat
  let xs = map (\i -> (distsA[i] - distsB[i] + side) / 2) (iota n)
  let ys = map (\i -> (distsA[i] + distsB[i] - side) / 2) (iota n)
  let coords =
    [ [xs[1], xs[2], xs[3], xs[2026]]
    , [ys[1], ys[2], ys[3], ys[2026]]
    ]
  let transformed = map (\M -> matmul M coords) transform_matrices
  let (x0, y0) = (47i64, 30i64)
  let (x1, y1) = (29i64, 59i64)
  let (x2, y2) = (56i64, 35i64)
  let valid (t: [2][4]i64) =
    t[0, 1] - t[0, 0] == x1 - x0
    && t[1, 1] - t[1, 0] == y1 - y0
    && t[0, 2] - t[0, 0] == x2 - x0
    && t[1, 2] - t[1, 0] == y2 - y0
  let matches = map valid transformed
  let t = transformed[head (filter (\i -> matches[i]) (indices transformed))]
  let (anchor_x, anchor_y) = (t[0, 0], t[1, 0])
  let (target_x, target_y) = (t[0, 3], t[1, 3])
  in ( target_x + x0 - anchor_x
     , target_y + y0 - anchor_y
     )

def parse (inp: []char) : [](i64, []bool) =
  let (get_id, ids) = split (\c -> c == '-' || c == ',' || c == '\n') inp
  let cnt = i64.maximum (map (\i -> i64.i32 <| atoi (get_id i)) ids) + 1
  let (get, ls) = lines inp
  in map (\l ->
            let (get_ps, ps) = (split (== '-') (get l))
            let src = i64.i32 (atoi (get_ps ps[0]))
            let (get_vs, vs) = split (== ',') (get_ps ps[1])
            let vls = map (\c -> i64.i32 (atoi (get_vs c))) vs
            in (src, scatter (replicate cnt false) vls (map (const true) vls)))
         ls

entry test_part1 inp = parse inp |> part1

entry main (inp: []char) =
  let (x, (y, z)) = parse inp |> (part1 &&& part2)
  in (x, y, z)
