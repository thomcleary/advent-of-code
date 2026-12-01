import argv
import gleam/int
import gleam/io
import gleam/result
import lib/aoc

pub fn main() {
  case argv.load().arguments {
    [] -> usage()
    [first, ..] ->
      case aoc.parse_day(first) {
        Ok(day) ->
          case solve(day) {
            Ok(_) -> Nil
            Error(err) -> io.println(err)
          }
        Error(_) -> usage()
      }
  }
}

fn usage() {
  io.println("usage: gleam run [day]")
}

fn solve(day: aoc.Day) -> Result(Nil, String) {
  use input <- result.try(aoc.read_input(day))

  let #(part1, part2) = aoc.day_to_parts(day)

  let part1_result = part1(input)
  let part2_result = part2(input)

  print_part(1, part1_result)
  print_part(2, part2_result)

  Ok(Nil)
}

fn print_part(part: Int, answer: Result(String, String)) -> Nil {
  io.println(
    "Part "
    <> int.to_string(part)
    <> ": "
    <> case answer {
      Ok(answer) -> answer
      Error(err) -> err
    },
  )
}
