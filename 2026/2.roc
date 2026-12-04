app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

import pf.Path
import pf.Stdout

instruction_offset = |instruction| {
  match instruction {
    'r' => 0.I64
    'o' => 1
    'y' => 2
    'g' => 3
    'b' => 4
    'v' | _ => 5
  }
}

next = |index, offset| {
  bumped = index + 1
  bumped + (600000 + offset - bumped) % 6 # heh heh heh
}

main! = |_args| {
  first_line = Path.read_utf8!("2.txt")?

  instructions = List.from_iter(
    first_line.trim_end().iter_utf8()
  ).map(instruction_offset)
  
  p1_end = instructions.fold(0, next)
  Stdout.line!(p1_end.to_str())?
  
  p2_end = instructions.map(|x| (x + 5) % 6).sort().rev().map(|x| (x + 1) % 6).fold(0, next)
  Stdout.line!(p2_end.to_str())?
  
  Ok({})
}
