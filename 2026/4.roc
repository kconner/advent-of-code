app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

import pf.Path
import pf.Stdout

pattern_term = |char| {
  match char {
    '?' => Wild
    c => Given(c)
  }
}

compact : List(Try(item, [OutOfBounds])) -> List(item)
compact = |list| {
  list.join_map(|item| {
    match item {
      Ok(i) => [i]
      Err(_) => []
    }
  })
}

zip_chunks = |list, period| {
  chunks = list.chunks_of(period)
  offsets = (0 ..< period).iter() |> List.from_iter
  offsets.map(|offset| {
    chunks.map(|chunk| chunk.get(offset)) |> compact
  })
}

all_equal = |list| {
  match list {
    [] | [_] => True
    [first, .. as rest] => rest.fold(True, |acc, next| {
      acc and first == next
    })
  }
}

instruction_count = |pattern| {
  # find the first chunking period for which
  # items at the same offset across all chunks
  # which aren't wild
  # are all equal.
  pattern_length = pattern.len()
  (1 ..< pattern_length)
    .iter()
    |> List.from_iter
    .fold_until(pattern_length, |worst, period| {
      repeatable = pattern
        |> zip_chunks(period)
        .all(|column| column.drop_if(|item| item == Wild) |> all_equal)
      if (repeatable) Break(period) else Continue(worst)
    })
}

main! = |_args| {
  input = Path.read_utf8!("4.txt")?
  lines = input.trim_end().split_on("\n")
  patterns = lines.map(|line| {
    line.iter_utf8().map(pattern_term) |> List.from_iter
  })

  split_count = patterns.map(instruction_count).sum()
  Stdout.line!(split_count.to_str())?

  combined_count = patterns.join() |> instruction_count
  Stdout.line!(combined_count.to_str())?
  
  Ok({})
}
