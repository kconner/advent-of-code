app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

import pf.Path
import pf.Stdout

compact : List(Try(item, [Bogus])) -> List(item)
compact = |list| {
  list.join_map(|item| {
    match item {
      Ok(i) => [i]
      Err(_) => []
    }
  })
}

key = |chars| {
  match chars {
    "[oct]" => Ok(Octalify)
    "[bksp]" => Ok(Delete)
    "[*${a}]" => Ok(Multiply(a))
    "[/${a}]" => Ok(Divide(a))
    "[${a}->${b}]" => Ok(Replace(a, b))
    "[${a}]" => Ok(Append(a))
    _ => Err(Bogus)
  }
}

key_to_str = |k| {
  match k {
    Append(a) => "[${a}]"
    Multiply(a) => "[*${a}]"
    Divide(a) => "[/${a}]"
    Replace(a, b) => "[${a}->${b}]"
    Octalify => "[oct]"
    Delete => "[bksp]"
  }
}

to_u64 = |s| {
  s.iter_utf8().fold(0, |acc, char| {
    10 * acc + (char - '0'.U8).to_u64()
  })
}

or_zero = |s| {
  match s {
    "" => "0"
    v => v
  }
}

# [A]: When pressed, appends A to the displayed value. (If the displayed value was 0, it is replaced with A instead.) So, if the screen currently shows 0, pushing [3] once would change the value to 3, and pushing it a second time would change the value to 33.
append : Str, Str -> Str
append = |value, a| {
  match value {
    "0" => a
    acc => acc.concat(a)
  }
}

# [*A]: When pressed, multiplies the displayed value by A. If the screen currently shows 0, pushing [*11] once would leave the value as 0; if the screen currently shows 123, pushing [*11] would change the value to 1353.
multiply = |value, a| {
  (value |> to_u64 * a |> to_u64).to_str()
}

# [/A]: When pressed, divides the displayed value by A, rounded down. If the screen currently shows 118, pushing [/7] would change the value to 16; pushing [/7] again would change the value to 2.
divide = |value, a| {
  (value |> to_u64 / a |> to_u64).to_str()
}

# [A->B]: When pressed, replaces all instances of A in the displayed value with B. If the screen currently shows 101, pushing [1->8] would change the value to 808. If the screen currently shows 0, pushing [0->8] would change the value to 8.

# [oct]: When pressed, replaces the displayed value with the digits of its octal representation. If the screen currently shows 123, pushing [oct] would change the value to 173; pushing [oct] a second time would change the value to 255.
octalify = |s| {
  var $rest = s |> to_u64
  var $acc = ""
  while 0 < $rest {
    $acc = "${($rest % 8).to_str()}${$acc}"
    $rest = $rest / 8
  }
  $acc |> or_zero
}

# [bksp]: When pressed, removes the rightmost digit of the displayed value. (If the displayed value only had one digit, the value becomes 0 instead.) If the screen currently shows 26, pushing [bksp] would change the value to 2; pushing [bksp] a second time would change the value to 0, and pushing [bksp] again would leave the value as 0.
delete = |acc| {
  acc.iter_utf8()
    |> List.from_iter
    .drop_last(1)
    |> Str.from_utf8_lossy
    |> or_zero
}

type = |acc, k| {
  match k {
    Append(a) => append(acc, a)
    Multiply(a) => multiply(acc, a)
    Divide(a) => divide(acc, a)
    Replace(a, b) => acc.replace_each(a, b)
    Octalify => octalify(acc)
    Delete => delete(acc)
  }
}

combinations : List(a), U64 -> List(List(a))
combinations = |options, count| {
  match count {
    1 => options.map(|item| [item])
    n => options.map(|item| {
      combinations(options, n - 1)
        .map(|choices| choices.append(item))
    }).join()
  }
}

main! = |_args| {
  input = Path.read_utf8!("5.txt")?
  keys = input.trim_end().split_on(" ").map(key) |> compact
  

  Stdout.line!(octalify("9"))?
  
  all_combinations = combinations(keys, 1)
    .concat(combinations(keys, 2))
    .concat(combinations(keys, 3))
  
  for choices in all_combinations {
    Stdout.line!("${choices.map(key_to_str) |> Str.join_with("")}")?
    Stdout.line!("=> ${choices.fold("0", type)}")?
  }
  
  unique_results = all_combinations
    .map(|sequence| sequence.fold("0", type))
    .map(to_u64)
    .fold(Dict.empty(), |acc, result| acc.insert(result, True))
    .keys()
    .sort()

  for item in unique_results {
    Stdout.line!(item.to_str())?
  }

  Stdout.line!(unique_results.sum().to_str())?

  Stdout.line!("two")?
  
  
  Ok({})
}
