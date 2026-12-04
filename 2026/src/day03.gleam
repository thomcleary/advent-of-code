import gleam/int
import gleam/list
import gleam/result
import gleam/set
import gleam/string

pub const part1_answer = "298"

pub const part2_answer = "TODO"

pub fn part1(input: String) -> Result(String, String) {
  use map <- result.map(parse_map(input))

  map.tiles
  |> list.filter(fn(tile) { tile.kind == Tree })
  |> list.fold(from: 0, with: fn(squares, tile) {
    let rows_remaining = map.size.row - tile.position.row - 1
    let columns_remaining = map.size.column - tile.position.column - 1
    let max_size = int.min(rows_remaining, columns_remaining)

    squares
    + int.range(from: 1, to: max_size + 1, with: 0, run: fn(acc, i) {
      let top_right =
        Position(row: tile.position.row, column: tile.position.column + i)
      let bottom_left =
        Position(row: tile.position.row + i, column: tile.position.column)
      let bottom_right =
        Position(row: tile.position.row + i, column: tile.position.column + i)

      let corners = [top_right, bottom_left, bottom_right]

      case list.all(corners, set.contains(map.trees, _)) {
        True -> acc + 1
        False -> acc
      }
    })
  })
  |> int.to_string
}

pub fn part2(input: String) -> Result(String, String) {
  Ok("TODO")
}

type Position {
  Position(row: Int, column: Int)
}

type Tile {
  Tree
  Ground
}

type MapTile {
  MapTile(position: Position, kind: Tile)
}

type Map {
  Map(tiles: List(MapTile), trees: set.Set(Position), size: Position)
}

fn parse_map(input: String) -> Result(Map, String) {
  let rows =
    input
    |> string.trim
    |> string.split(on: "\n")
    |> list.map(fn(row) { row |> string.to_graphemes })

  let size =
    Position(
      row: rows |> list.length,
      column: rows |> list.transpose |> list.length,
    )

  use map <- result.map(
    rows
    |> list.index_map(fn(row, r) {
      row
      |> list.index_map(fn(tile, c) { #(Position(row: r, column: c), tile) })
      |> list.try_map(fn(square) {
        let #(position, tile) = square
        case tile {
          "." -> Ok(MapTile(position, Ground))
          "#" -> Ok(MapTile(position, Tree))
          _ -> Error("Invalid tile: " <> tile)
        }
      })
    })
    |> result.all
    |> result.map(list.flatten),
  )

  let trees =
    map
    |> list.filter_map(fn(square) {
      case square.kind {
        Tree -> Ok(square.position)
        _ -> Error(Nil)
      }
    })
    |> set.from_list

  Map(map, trees, size)
}
