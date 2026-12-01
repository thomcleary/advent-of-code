import gleam/dict
import gleam/int
import gleam/list
import gleam/option
import gleam/pair
import gleam/result
import gleam/string

pub const part1_answer = "26547168"

pub fn part1(input: String) -> Result(String, String) {
  input
  |> parse_ids
  |> result.map(count_ids)
  |> result.map(fn(ids) {
    ids
    |> dict.to_list
    |> list.sort(by: fn(a, b) { int.compare(b.1, a.1) })
    |> list.take(3)
    |> list.map(pair.first)
    |> list.reduce(int.multiply)
    |> result.replace_error("ID list is empty")
  })
  |> result.flatten
  |> result.map(int.to_string)
}

pub const part2_answer = "TODO"

pub fn part2(input: String) -> Result(String, String) {
  Error("TODO")
}

pub fn parse_ids(input: String) -> Result(List(Int), String) {
  input
  |> string.trim()
  |> string.split(on: "\n")
  |> list.try_map(int.parse)
  |> result.replace_error("Non integer ID found")
}

pub fn count_ids(ids: List(Int)) -> dict.Dict(Int, Int) {
  ids
  |> list.fold(from: dict.new(), with: fn(acc, id) {
    acc
    |> dict.upsert(id, fn(count) {
      case count {
        option.Some(c) -> c + 1
        option.None -> 1
      }
    })
  })
}
