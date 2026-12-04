import day03
import gleam/result
import lib/aoc

pub fn part1_test() {
  assert aoc.Day03
    |> aoc.read_input
    |> result.try(day03.part1)
    == Ok(day03.part1_answer)
}

pub fn part2_test() {
  assert aoc.Day03
    |> aoc.read_input
    |> result.try(day03.part2)
    == Ok(day03.part2_answer)
}
