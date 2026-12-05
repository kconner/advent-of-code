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

append : Str, Str -> Str
append = |value, a| {
  match value {
    "0" => a
    acc => acc.concat(a)
  }
}

multiply = |value, a| {
  (value |> to_u64 * a |> to_u64).to_str()
}

divide = |value, a| {
  (value |> to_u64 / a |> to_u64).to_str()
}

octalify = |s| {
  var $rest = s |> to_u64
  var $acc = ""
  while 0 < $rest {
    $acc = "${($rest % 8).to_str()}${$acc}"
    $rest = $rest / 8
  }
  $acc |> or_zero
}

delete = |acc| {
  acc.iter_utf8()
    |> List.from_iter
    .drop_last(1)
    |> Str.from_utf8_lossy
    |> or_zero
}

type = |acc, k| {
  proposed = match k {
    Append(a) => append(acc, a)
    Multiply(a) => multiply(acc, a)
    Divide(a) => divide(acc, a)
    Replace(a, b) => acc.replace_each(a, b)
    Octalify => octalify(acc)
    Delete => delete(acc)
  }
  
  if (proposed.count_utf8_bytes() <= 4) proposed else acc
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

combinations_up_to_count = |options, max| {
  ((1..=max).iter() |> List.from_iter)
    .fold([], |acc, count| {
      acc.concat(combinations(options, count))
    })
}

unique_results = |options, set, value| {
  options
    .fold(set, |acc, option| {
      next = type(value, option)
      if next == value or acc.contains(next) {
        acc
      } else {
        unique_results(options, acc.insert(next, True), next)
      }
    })
}

sum_of_keys = |dict| {
   dict.keys().map(to_u64).sum()
}

main! = |_args| {
  input = Path.read_utf8!("5.txt")?
  keys = input.trim_end().split_on(" ").map(key) |> compact
  
  sum_with_3_choices = combinations_up_to_count(keys, 3)
    .map(|sequence| sequence.fold("0", type)) 
    .fold(Dict.empty(), |acc, result| acc.insert(result, True))
    |> sum_of_keys
  Stdout.line!(sum_with_3_choices.to_str())?

  sum_with_any_choices = unique_results(keys, Dict.empty(), "0")
    |> sum_of_keys
  Stdout.line!(sum_with_any_choices.to_str())?

  Ok({})
}
