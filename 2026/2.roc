# app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

# import File
# import Stdout

# ok i'm copy-pasting to the repl today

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
  # reader = File.open_reader!("2.test.txt")
  # first_line = reader.read_line!()?
  # first_line = "obbvb\n"
  # first_line = "rybryb\n"
  first_line = "yrrvoovroovyyvvrgvryrrygrryorrvrrovryroyyvoyrorgggoygrrrryyvrrryryogrovvgogvvvyvroroyrooygyyvyygyogyrvyyryyyogvrrygygyroygygrgyorgooyovgvvyrgyrygvgyogrvgrrvyrrgvovvvyyggorvvrryrygyrryyyyggoyyrgyyorvyororovygrrgvogyroogyrvrrrygyvryvryrvgrvggrrrrrrroryrvygrrvgryrvyygovgyyoyrrrvvrrrrvgryrrgyoorgrroyvvvgryyrryyyryyovvvoryvovoyrgryvvgrrggyrvryyvygvyrrrygyyoryrvrrrorryyryvvrggyygyoyvvgvgvvvovrvryvrrrrryvrrgryyvyvyryvovvoryvvgryvrorrrryrrvvyvororggrrvvrvggyvrvyrrvrroyyygryrgyvrroygoyygvvyvyvgrvgrvyovyrrryyoryvrrgoyoyyrrovryovryyoryyroggrrororyrrggovvyovyorrvrryyyorygyyrvrgroovyoyryvrgyorvvgvyryvvgrygyvyyrvovooyvyrvyyrryvvvyrvvyyyoyvvggygyvvrrrrorgyyvgroryvyyovroyrrvgvvvvvoorrvyvygvvyrrooryvvgyvyrrororvrgrogogyrrgvygorrggvyyyoyrrrrrrvyyvggvyyovrrvygyoggyyyoyyvgrvgroyvyvoovvryyyyyogvryvyvrvvvygorvrgvrovryroyoyyvvoyyogyrrrvryryryvyvyyyyyorgyyrgoyroyvovgyrryyrovgvggryvoggryrvrvrrrggyogyrrrrovrovyyyorrgyoygvvyyyvrrovggorgrvyroyyvvyrrrgvvyroryrovrrrggryvrrryoryyorroyyyyooroogvvovyvgrryrgoyoyyyyyvvgyovyrvroryyvrrrygoyryrrvorvyygvrvgyyrrvyroyy\n"

  instructions = List.from_iter(
    first_line.trim_end().iter_utf8()
  ).map(instruction_offset)
  
  _p1_end = instructions.fold(0, next)
  
  _p2_end = instructions.map(|x| (x + 5) % 6).sort().rev().map(|x| (x + 1) % 6).fold(0, next)
  
  # Stdout.print!(end.to_str)
  
  Ok({})
}
