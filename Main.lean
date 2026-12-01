import Days.Day1

def parts := [
  (Days.Day1.part1, Days.Day1.part2)
  ]

def invoke (day part: Nat) : IO Unit := do
    IO.println s!"invoking {day} {part}"
    let some (p1, p2) := parts[day - 1]? | panic! s!"day must be between 1 and {parts.length}"
    match part with
    | 1 => p1
    | 2 => p2
    | _ => panic! "part must either be 1 or 2"


def main (args: List String) : IO Unit := do
  match args with
  | [day, part] => do
    let some day := day.toNat? | IO.eprintln s!"couldn't parse day '{day}'"
    let some part := part.toNat? | IO.eprintln s!"couldn't parse part '{part}'"
    invoke day part
  | _ => IO.eprintln "expected day and part args"
