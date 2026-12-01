import day01
import gleam/result
import lib/aoc

pub fn part1_test() {
  assert aoc.Day01
    |> aoc.read_input
    |> result.try(day01.part1)
    == Ok(day01.part1_answer)
}

pub fn part2_test() {
  todo

  assert aoc.Day01
    |> aoc.read_input
    |> result.try(day01.part2)
    == Ok(day01.part2_answer)
}
