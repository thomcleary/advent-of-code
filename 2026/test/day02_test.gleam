import day02
import gleam/int
import gleam/result
import lib/aoc

// pub fn part1_example1_test() {
//   let program = "obbvb"

//   let actual = day02.part1(program)

//   assert actual == Ok(int.to_string(16))
// }

// pub fn part1_example2_test() {
//   let program = "roygbv"

//   let actual = day02.part1(program)

//   assert actual == Ok(int.to_string(11))
// }

// pub fn part1_example3_test() {
//   let program = "vbgyor"

//   let actual = day02.part1(program)

//   assert actual == Ok(int.to_string(30))
// }

// pub fn part1_example4_test() {
//   let program = "vvvvvv"

//   let actual = day02.part1(program)

//   assert actual == Ok(int.to_string(35))
// }

// pub fn part1_test() {
//   assert aoc.Day02
//     |> aoc.read_input
//     |> result.try(day02.part1)
//     == Ok(day02.part1_answer)
// }

pub fn part2_example1_test() {
  let program = "rybryb"

  let actual = day02.part2(program)

  assert actual == Ok(int.to_string(32))
}

pub fn part2_example2_test() {
  let program = "vrvbvg"

  let actual = day02.part2(program)

  assert actual == Ok(int.to_string(33))
}

pub fn part2_example3_test() {
  let program = "groovyyoyo"

  let actual = day02.part2(program)

  assert actual == Ok(int.to_string(55))
}

pub fn part2_example4_test() {
  let program = "roygbvroygbvroygbv"

  let actual = day02.part2(program)

  assert actual == Ok(int.to_string(103))
}

pub fn part2_test() {
  assert aoc.Day02
    |> aoc.read_input
    |> result.try(day02.part2)
    == Ok(day02.part2_answer)
}
