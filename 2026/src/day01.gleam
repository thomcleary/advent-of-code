import gleam/dict
import gleam/int
import gleam/list
import gleam/option
import gleam/pair
import gleam/result
import gleam/string

pub const part1_answer = "26547168"

pub const part2_answer = "44242704"

pub fn part1(input: String) -> Result(String, String) {
  use ids <- result.try(parse_ids(input))

  ids
  |> count_ids
  |> multiply_top_three(most: Common)
  |> result.map(int.to_string)
}

pub fn part2(input: String) -> Result(String, String) {
  use ids <- result.try(parse_ids(input))

  ids
  |> count_ids
  |> multiply_top_three(most: Uncommon)
  |> result.map(int.to_string)
}

type Frequency {
  Common
  Uncommon
}

fn parse_ids(input: String) -> Result(List(Int), String) {
  input
  |> string.trim()
  |> string.split(on: "\n")
  |> list.try_map(int.parse)
  |> result.replace_error("Non integer ID found")
}

fn count_ids(ids: List(Int)) -> dict.Dict(Int, Int) {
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

fn multiply_top_three(
  counts: dict.Dict(Int, Int),
  most most: Frequency,
) -> Result(Int, String) {
  counts
  |> dict.to_list
  |> list.sort(by: fn(a, b) {
    case most {
      Common -> int.compare(b.1, a.1)
      Uncommon -> int.compare(a.1, b.1)
    }
  })
  |> list.take(3)
  |> list.map(pair.first)
  |> list.reduce(int.multiply)
  |> result.replace_error("ID list is empty")
}
