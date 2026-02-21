import gleam/int
import gleam/list
import gleam/order
import gleam/result
import gleam/string
import simplifile

pub type Point {
  Point3(x: Int, y: Int)
}

fn parse(line: String) {
  let assert [x, y] =
    line |> string.split(",") |> list.map(int.parse) |> result.values()
  Point3(x, y)
}

fn part1(points: List(Point)) {
  let combos = points |> list.combination_pairs()
  let assert Ok(largest) =
    combos
    |> list.map(fn(combo) {
      let #(p1, p2) = combo
      // `+ 1` because we need length of side, not difference between points
      let area =
        int.absolute_value(p1.x - p2.x + 1)
        * int.absolute_value(p1.y - p2.y + 1)
      #(combo, area)
    })
    |> list.sort(fn(l, r) { order.reverse(int.compare)(l.1, r.1) })
    |> list.first()

  largest
}

pub fn main() {
  let assert Ok(contents) =
    simplifile.read(from: "../../inputs/2025/Day9/input.txt")
    |> result.map(string.trim)
    |> result.map(string.split(_, "\n"))

  let points = contents |> list.map(parse)

  echo part1(points)
}
