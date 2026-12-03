import Std

namespace Days.Day2

-- Define pattern 'roygbv' as 0 1 2 3 4 5

def letter_to_pos (c: Char) : Int :=
  match c with
  | 'r' => 0 | 'o' => 1 | 'y' => 2 | 'g' => 3 | 'b' => 4 | 'v' => 5
  | _ => panic! s!"Unexpected char '{c}'"

def parse := List.map letter_to_pos ∘ String.toList

def move (pos: Int) (seek: Int): Int :=
  if seek > pos then
    seek - pos
  else
    (6 - pos) + seek

def part1 (data: String): String :=
 parse data
 |> List.foldl (fun (pos, dist) target => (target, dist + move pos target)) (0, 0)
 |>.2
 |> toString

partial def walk (pos: Int) (choices: List Int): Int :=
  match choices
    |> List.map (fun c => (c, move pos c))
    |> List.maxOn? Prod.snd
  with
  | none => 0
  | some (next, dist) => dist + walk next (choices.erase next)

def part2 (data: String): String :=
  let prog := (parse data)
  walk (letter_to_pos 'r') prog |> toString

end Days.Day2

namespace Days.Day2.Tests

#guard move 0 1 = 1
#guard move 1 4 = 3
#guard move 4 4 = 6
#guard move 4 5 = 1
#guard move 5 4 = 5

#guard part1 "obbvb" = "16"
#guard part1 "roygbv" = "11"
#guard part1 "vbgyor" = "30"
#guard part1 "vvvvvv" = "35"

#guard part2 "rybryb" = "32"
#guard part2 "vrvbvg" = "33"
#guard part2 "groovyyoyo" = "55"
#guard part2 "roygbvroygbvroygbv" = "103"

end Days.Day2.Tests
