import gleam/int
import gleam/list
import gleam/order
import gleam/result
import gleam/string

pub const part1_answer = "3773"

pub const part2_answer = "TODO"

pub fn part1(input: String) -> Result(String, String) {
  use program <- result.try(parse_program(input))

  let final_state =
    program
    |> list.fold(
      from: ProgramState(current_waypoint: Red, distance_travelled: 0),
      with: fn(state, next_waypoint) {
        ProgramState(
          current_waypoint: next_waypoint,
          distance_travelled: state.distance_travelled
            + distance(from: state.current_waypoint, to: next_waypoint),
        )
      },
    )

  final_state.distance_travelled
  |> int.to_string
  |> Ok
}

pub fn part2(input: String) -> Result(String, String) {
  Ok("TODO")
}

type Waypoint {
  Red
  Orange
  Yellow
  Green
  Blue
  Violet
}

type ProgramState {
  ProgramState(current_waypoint: Waypoint, distance_travelled: Int)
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

fn distance(from from: Waypoint, to to: Waypoint) -> Int {
  let from = waypoint_to_int(from)
  let to = waypoint_to_int(to)

  case int.compare(from, to) {
    order.Eq -> 6
    order.Lt -> {
      to - from
    }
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
