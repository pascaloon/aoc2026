import Std

namespace Days.Day1


def parse (data: String) : List Int :=
  data |>.split Char.isWhitespace |>.map String.Slice.toInt! |>.toList

def filter_top3 (sort: (Int × Int) → (Int × Int) → Bool) (data: String) : String :=
  let update (scores: Std.HashMap Int Int) (v: Int) :=
    let newScore := match scores[v]? with
    | some score => score + 1
    | none => 0
    scores.insert v newScore

  parse data
  |> List.foldl update {}
  |> Std.HashMap.toList
  |>.mergeSort sort
  |> List.take 3
  |> List.map (fun a => a.1)
  |> List.foldl (· * ·) 1
  |> toString

def part1 := filter_top3 (fun a b => a.2 > b.2)

def part2 := filter_top3 (fun a b => a.2 < b.2)

end Days.Day1


namespace Days.Day1.Tests

def testData := "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76"

-- #eval part1 testData
#guard part1 testData = "186276"

-- #eval part2 testData
#guard part2 testData = "193050"

end Days.Day1.Tests
