import gleam/int
import gleam/list
import gleam/order
import gleam/pair
import gleam/result
import gleam/string

pub const part1_answer = "3773"

pub const part2_answer = "6151"

pub fn part1(input: String) -> Result(String, String) {
  use program <- result.map(parse_program(input))

  program
  |> run
  |> int.to_string
}

pub fn part2(input: String) -> Result(String, String) {
  use program <- result.map(parse_program(input))

  program
  |> rearrange
  |> run
  |> int.to_string
}

type Waypoint {
  Red
  Orange
  Yellow
  Green
  Blue
  Violet
}

fn parse_program(input: String) -> Result(List(Waypoint), String) {
  input
  |> string.trim
  |> string.split(on: "")
  |> list.try_map(fn(char) {
    case char {
      "r" -> Ok(Red)
      "o" -> Ok(Orange)
      "y" -> Ok(Yellow)
      "g" -> Ok(Green)
      "b" -> Ok(Blue)
      "v" -> Ok(Violet)
      _ -> Error("Invalid waypoint: " <> char)
    }
  })
}

fn run(program: List(Waypoint)) -> Int {
  {
    program
    |> list.fold(from: #(Red, 0), with: fn(state, next_waypoint) {
      let #(current_waypoint, distance_travelled) = state
      #(
        next_waypoint,
        distance_travelled + distance(from: current_waypoint, to: next_waypoint),
      )
    })
  }
  |> pair.second
}

fn rearrange(program: List(Waypoint)) -> List(Waypoint) {
  [Red, Violet, Blue, Green, Yellow, Orange]
  |> list.flat_map(fn(waypoint) {
    program |> list.filter(fn(w) { w == waypoint })
  })
}

fn distance(from from: Waypoint, to to: Waypoint) -> Int {
  let from = waypoint_to_int(from)
  let to = waypoint_to_int(to)

  case int.compare(from, to) {
    order.Eq -> 6
    order.Lt -> to - from
    order.Gt -> 6 - { from - to }
  }
}

fn waypoint_to_int(waypoint: Waypoint) -> Int {
  case waypoint {
    Red -> 1
    Orange -> 2
    Yellow -> 3
    Green -> 4
    Blue -> 5
    Violet -> 6
  }
}
