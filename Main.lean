import Days.Day1
import Days.Day2

def parts := [
  (Days.Day1.part1, Days.Day1.part2),
  (Days.Day2.part1, Days.Day2.part2)
  ]

def invoke (day part: Nat) : IO String := do
    let some (p1, p2) := parts[day - 1]? | panic! s!"day must be between 1 and {parts.length}"
    let data ← IO.FS.readFile (s!"Days/Day{day}.txt")

    return match part with
    | 1 => p1 data
    | 2 => p2 data
    | _ => panic! "part must either be 1 or 2"


def main (args: List String) : IO Unit := do
  match args with
  | [day, part] => do
    let some day := day.toNat? | IO.eprintln s!"couldn't parse day '{day}'"
    let some part := part.toNat? | IO.eprintln s!"couldn't parse part '{part}'"
    invoke day part >>= IO.println
  | _ => IO.eprintln "expected day and part args"
