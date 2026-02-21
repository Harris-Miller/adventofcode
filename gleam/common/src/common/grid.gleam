import common/list as listc
import common/pair as pairc
import gleam/dict.{type Dict}
import gleam/int
import gleam/io
import gleam/list
import gleam/pair
import gleam/result
import gleam/set
import gleam/string
import gleam/string_tree

/// #(row, col)
pub type Point =
  #(Int, Int)

pub type Grid(a) =
  Dict(Point, a)

pub fn make_empty(num_rows: Int, num_cols: Int, fill: a) -> Grid(a) {
  let rows = int.range(0, num_rows, [], list.prepend) |> list.reverse()
  let cols = int.range(0, num_cols - 1, [], list.prepend) |> list.reverse()

  list.flat_map(rows, fn(row) {
    list.map(cols, fn(col) { #(#(row, col), fill) })
  })
  |> dict.from_list
}

pub fn parse(str: String, with parser: fn(String) -> b) {
  str
  |> string.trim()
  |> string.split("\n")
  |> list.index_map(fn(values, row) {
    values
    |> string.split("")
    |> list.index_map(fn(value, col) { #(#(row, col), parser(value)) })
  })
  |> list.flatten()
  |> dict.from_list
}

pub fn get_boundaries(points: List(Point)) {
  let #(xs, ys) =
    points |> list.unzip() |> pairc.map_both(list.sort(_, int.compare))

  let assert Ok(start_x) = xs |> list.first() |> result.map(int.subtract(_, 1))
  let assert Ok(start_y) = ys |> list.first() |> result.map(int.subtract(_, 1))
  let assert Ok(end_x) = xs |> list.last() |> result.map(int.add(_, 1))
  let assert Ok(end_y) = ys |> list.last() |> result.map(int.add(_, 1))

  let boundaries = #(#(start_x, start_y), #(end_x, end_y))
  boundaries
}

pub fn get_maxes(grid: Grid(a)) -> Point {
  let row_max = grid |> dict.keys() |> list.map(pair.first) |> listc.maximum()
  let col_max = grid |> dict.keys() |> list.map(pair.second) |> listc.maximum()
  #(row_max, col_max)
}

pub fn get_neighbors4(point: Point) -> List(Point) {
  let #(row, col) = point
  [#(row, col - 1), #(row + 1, col), #(row, col + 1), #(row - 1, col)]
}

pub fn get_neighbors8(point: Point) -> List(Point) {
  let #(row, col) = point
  [
    #(row - 1, col - 1),
    #(row - 1, col),
    #(row - 1, col + 1),
    #(row, col + 1),
    #(row + 1, col + 1),
    #(row + 1, col),
    #(row + 1, col - 1),
    #(row, col - 1),
  ]
}

pub fn to_string(
  from points: List(Point),
  using fun: fn(Point) -> String,
) -> String {
  let #(#(row_min, col_min), #(row_max, col_max)) = get_boundaries(points)

  let rows = int.range(row_min, row_max + 1, [], list.prepend) |> list.reverse()
  let cols = int.range(col_min, col_max + 1, [], list.prepend) |> list.reverse()

  list.map(rows, fn(row) {
    list.fold(cols, string_tree.new(), fn(sb, col) {
      string_tree.append(sb, fun(#(row, col)))
    })
    |> string_tree.to_string()
  })
  |> string.join("\n")
}

pub fn debug(points: List(Point), using fun: fn(Point) -> String) {
  points
  |> to_string(fun)
  |> string.split("\n")
  |> list.each(io.println)
  io.println("")
}

pub fn square_from_points(btm_left: Point, top_right: Point) {
  let #(r1, c1) = btm_left
  let #(r2, c2) = top_right
  let rows = int.range(r1, r2, [], list.prepend) |> list.reverse()
  let cols = int.range(c1, c2, [], list.prepend) |> list.reverse()
  list.flat_map(rows, fn(row) { list.map(cols, fn(col) { #(row, col) }) })
}

pub fn to_std_char(b: Bool) -> String {
  case b {
    False -> "."
    True -> "#"
  }
}

pub fn fill_corner_to_corner(p1: Point, p2: Point) -> List(Point) {
  let assert [x_min, x_max] = [p1.0, p2.0] |> list.sort(int.compare)
  let assert [y_min, y_max] = [p1.1, p2.1] |> list.sort(int.compare)

  let xs = int.range(x_min, x_max + 1, [], list.prepend)
  let ys = int.range(y_min, y_max + 1, [], list.prepend)

  xs |> list.flat_map(fn(x) { ys |> list.map(pair.new(x, _)) })
}

/// expects both x/y in point to be positive and non-zero
pub fn zero_zero_to_point(point: Point) -> List(Point) {
  fill_corner_to_corner(#(0, 0), point)
}

pub fn is_contained(point p: Point, boundaries boundaries: #(Point, Point)) {
  let #(l, r) = boundaries
  l.0 <= p.0 && p.0 <= r.0 && l.1 <= p.1 && p.1 <= r.1
}
