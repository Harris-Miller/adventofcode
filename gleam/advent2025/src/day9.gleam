import common/grid as gridc
import common/list as listc
import common/pair as pairc
import gleam/bool
import gleam/dict
import gleam/function
import gleam/int
import gleam/list
import gleam/order
import gleam/pair
import gleam/result
import gleam/set.{type Set}
import gleam/string
import simplifile

type Point =
  #(Int, Int)

fn debug(points: List(Point)) {
  let #(min_point, max_point) = gridc.get_boundaries(points)
  echo #(min_point, max_point)
  let s = set.from_list(points)

  gridc.debug(points, fn(k) {
    case set.contains(s, k) {
      True -> "#"
      False -> "."
    }
  })
}

fn parse(line: String) {
  let assert [c, r] =
    line |> string.split(",") |> list.map(int.parse) |> result.values()
  // swap positions for easy debug printing
  #(r, c)
}

fn part1(points: List(Point)) {
  let combos = points |> list.combination_pairs()
  let assert Ok(largest) =
    combos
    |> list.map(fn(combo) {
      let #(p1, p2) = combo
      // `+ 1` because we need length of side, not difference between points
      let area =
        int.absolute_value(p1.0 - p2.0 + 1)
        * int.absolute_value(p1.1 - p2.1 + 1)
      #(combo, area)
    })
    |> list.sort(fn(l, r) { order.reverse(int.compare)(l.1, r.1) })
    |> list.first()

  largest
}

fn order_by_connected_loop(remaining: List(Point), connected: List(Point)) {
  case remaining {
    [] -> panic as "fuck"
    [last] -> [last, ..connected] |> list.reverse()
    _ -> {
      let assert Ok(point_from) = list.first(connected)
      let assert Ok(#(found, remaining)) =
        listc.find_pluck(remaining, fn(other) {
          point_from.0 == other.0 || point_from.1 == other.1
        })
      order_by_connected_loop(remaining, [found, ..connected])
    }
  }
}

fn order_by_connected(points: List(Point)) {
  let assert [start, ..remaining] = points
  order_by_connected_loop(remaining, [start])
}

fn connect_points(p1: Point, p2: Point) {
  let r = case p1.0 == p2.0 {
    True -> Ok(#(p1.1, p2.1))
    False -> Error(#(p1.0, p2.0))
  }

  let #(a1, a2) = case r {
    Ok(p) -> p
    Error(p) -> p
  }

  let nums = int.range(a1, a2, [], list.prepend)

  case r {
    Ok(_) -> list.map(nums, pair.new(p1.0, _))
    Error(_) -> list.map(nums, pair.new(_, p1.1))
  }
  |> list.reverse()
}

fn connect_loop(points: List(Point)) {
  case points {
    [p1, p2] -> {
      connect_points(p1, p2)
    }
    [p1, p2, ..rest] -> {
      connect_points(p1, p2) |> list.append(connect_loop([p2, ..rest]))
    }
    _ -> panic
  }
}

fn connect(points: List(Point)) {
  let assert Ok(head) = list.first(points)
  points
  |> list.append([head])
  |> connect_loop()
  |> list.reverse()
}

fn bfs_find_all(
  stack: List(Point),
  visited: Set(Point),
  boundaries: #(Point, Point),
  polygon: Set(Point),
) {
  use <- bool.guard(list.is_empty(stack), visited)

  let assert [point, ..rest] = stack

  let updated_visited = set.insert(visited, point)

  let next_points = {
    point
    |> gridc.get_neighbors4()
    |> list.filter(fn(p) {
      !set.contains(updated_visited, p)
      && gridc.is_contained(p, boundaries)
      && !set.contains(polygon, p)
    })
  }

  let updated_stack = next_points |> list.fold(rest, list.prepend)

  let outside =
    bfs_find_all(updated_stack, updated_visited, boundaries, polygon)

  outside
}

fn flood_fill_outside(points: List(Point)) {
  let #(xs, ys) =
    points |> list.unzip() |> pairc.map_both(list.sort(_, int.compare))

  let assert Ok(start_x) = xs |> list.first() |> result.map(int.subtract(_, 1))
  let assert Ok(start_y) = ys |> list.first() |> result.map(int.subtract(_, 1))
  let assert Ok(end_x) =
    xs |> list.reverse() |> list.first() |> result.map(int.add(_, 1))
  let assert Ok(end_y) =
    ys |> list.reverse() |> list.first() |> result.map(int.add(_, 1))

  let boundaries = #(#(start_x, start_y), #(end_x, end_y))
  echo boundaries

  // let polygon = order_by_connected(points) |> connect() |> set.from_list()
  let polygon = points |> connect() |> set.from_list()

  // polygon |> set.to_list() |> debug()

  bfs_find_all([#(start_x, start_y)], set.new(), boundaries, polygon)
}

fn part2(points: List(Point)) {
  flood_fill_outside(points)
}

pub fn main() {
  let assert Ok(contents) =
    simplifile.read(from: "../../inputs/2025/Day9/sample.txt")
    |> result.map(string.trim)
    |> result.map(string.split(_, "\n"))

  let points = contents |> list.map(parse)

  // part1(points)
  echo part2(points) |> set.size()
}
