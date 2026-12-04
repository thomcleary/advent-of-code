import day01
import day02
import day03
import gleam/erlang/application
import gleam/result
import simplifile

const application_name = "aoc2026"

type PartFn =
  fn(String) -> Result(String, String)

pub type Day {
  Day01
  Day02
  Day03
  // Day04
  // Day05
  // Day06
  // Day07
  // Day08
  // Day09
  // Day10
  // Day11
  // Day12
}

pub fn parse_day(str: String) -> Result(Day, Nil) {
  case str {
    "1" | "01" -> Ok(Day01)
    "2" | "02" -> Ok(Day02)
    "3" | "03" -> Ok(Day03)
    // "4" | "04" -> Ok(Day04)
    // "5" | "05" -> Ok(Day05)
    // "6" | "06" -> Ok(Day06)
    // "7" | "07" -> Ok(Day07)
    // "8" | "08" -> Ok(Day08)
    // "9" | "09" -> Ok(Day09)
    // "10" -> Ok(Day10)
    // "11" -> Ok(Day11)
    // "12" -> Ok(Day12)
    _ -> Error(Nil)
  }
}

pub fn day_to_parts(day: Day) -> #(PartFn, PartFn) {
  case day {
    Day01 -> #(day01.part1, day01.part2)
    Day02 -> #(day02.part1, day02.part2)
    Day03 -> #(day03.part1, day03.part2)
    // Day04 -> #(day04.part1, day04.part2)
    // Day05 -> #(day05.part1, day05.part2)
    // Day06 -> #(day06.part1, day06.part2)
    // Day07 -> #(day07.part1, day07.part2)
    // Day08 -> #(day08.part1, day08.part2)
    // Day09 -> #(day09.part1, day09.part2)
    // Day10 -> #(day10.part1, day10.part2)
    // Day11 -> #(day11.part1, day11.part2)
    // Day12 -> #(day12.part1, day12.part2)
  }
}

pub fn day_to_string(day: Day) -> String {
  case day {
    Day01 -> "01"
    Day02 -> "02"
    Day03 -> "03"
    // Day04 -> "04"
    // Day05 -> "05"
    // Day06 -> "06"
    // Day07 -> "07"
    // Day08 -> "08"
    // Day09 -> "09"
    // Day10 -> "10"
    // Day11 -> "11"
    // Day12 -> "12"
  }
}

pub fn read_input(day: Day) -> Result(String, String) {
  use priv <- result.try(
    application.priv_directory(application_name)
    |> result.replace_error(
      "No application with name [" <> application_name <> "] found",
    ),
  )
  let file_path = priv <> "/inputs/day" <> day_to_string(day) <> ".txt"

  simplifile.read(file_path)
  |> result.replace_error("Failed to read input file [" <> file_path <> "]")
}
