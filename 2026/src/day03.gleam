import gleam/int
import gleam/list
import gleam/result
import gleam/set
import gleam/string

pub const part1_answer = "298"

pub const part2_answer = "1119"

pub fn part1(input: String) -> Result(String, String) {
  use map <- result.map(parse_map(input))

  map
  |> count_squares(
    is_top_right: fn(top_left, tree) {
      tree.column > top_left.column && tree.row == top_left.row
    },
    to_corners: fn(top_left, top_right) {
      let column_diff = top_right.column - top_left.column

      let bottom_left =
        Position(row: top_left.row + column_diff, column: top_left.column)
      let bottom_right =
        Position(row: top_left.row + column_diff, column: top_right.column)

      [top_right, bottom_left, bottom_right]
    },
  )
  |> int.to_string
}

pub fn part2(input: String) -> Result(String, String) {
  use map <- result.map(parse_map(input))

  map
  |> count_squares(
    is_top_right: fn(top_left, tree) {
      tree.column > top_left.column && tree.row >= top_left.row
    },
    to_corners: fn(top_left, top_right) {
      let column_diff = top_right.column - top_left.column
      let row_diff = top_right.row - top_left.row

      let bottom_left =
        Position(
          row: top_left.row + column_diff,
          column: top_left.column - row_diff,
        )
      let bottom_right =
        Position(
          row: top_right.row + column_diff,
          column: top_right.column - row_diff,
        )

      [top_right, bottom_left, bottom_right]
    },
  )
  |> int.to_string
}

type Position {
  Position(row: Int, column: Int)
}

type Tile {
  Tree
  Ground
}

type Map =
  List(#(Position, Tile))

fn parse_map(input: String) -> Result(Map, String) {
  input
  |> string.trim
  |> string.split(on: "\n")
  |> list.map(fn(row) { row |> string.to_graphemes })
  |> list.index_map(fn(row, r) {
    row
    |> list.index_map(fn(tile, c) { #(Position(row: r, column: c), tile) })
    |> list.try_map(fn(square) {
      let #(position, tile) = square
      case tile {
        "." -> Ok(#(position, Ground))
        "#" -> Ok(#(position, Tree))
        _ -> Error("Invalid tile: " <> tile)
      }
    })
  })
  |> result.all
  |> result.map(list.flatten)
}

fn count_squares(
  map: Map,
  is_top_right is_top_right: fn(Position, Position) -> Bool,
  to_corners to_corners: fn(Position, Position) -> List(Position),
) -> Int {
  let tree_map =
    map
    |> list.filter_map(fn(tile) {
      let #(position, kind) = tile
      case kind {
        Tree -> Ok(position)
        Ground -> Error(Nil)
      }
    })

  let trees =
    tree_map
    |> set.from_list

  tree_map
  |> list.fold(from: 0, with: fn(squares, top_left) {
    let found =
      trees
      |> set.filter(fn(tree) { is_top_right(top_left, tree) })
      |> set.to_list
      |> list.map(fn(top_right) { to_corners(top_left, top_right) })
      |> list.map(fn(corners) {
        case list.all(corners, set.contains(trees, _)) {
          True -> 1
          False -> 0
        }
      })
      |> int.sum

    squares + found
  })
}
