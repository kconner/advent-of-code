app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

import pf.Path
import pf.Stdout

parse_cell : U8 -> [Tree, Ground, Newline]
parse_cell = |char| {
  match char {
    '#' => Tree
    '.' => Ground
    '\n' | _ => Newline
  }
}

at_square = |grid, x, y| {
  grid.get(x).ok_or([]).get(y) ?? OutOfBounds
}

main! = |_args| {
  input = Path.read_utf8!("3.txt")?
  
  grid = input.trim_end().iter_utf8() |> List.from_iter |> List.map(parse_cell) |> List.split_on(Newline)
  height = grid.len()
  width = grid.get(0).ok_or([]).len()
  
  # square frames in which we'll look for sets of four trees
  minxs = (0 ..< (width - 1)).iter() |> List.from_iter
  minys = (0 ..< (height - 1)).iter() |> List.from_iter
  frames = minxs.join_map(|minx| {
    minys.join_map(|miny| {
      sizes = (1 ..< (width - U64.max(minx, miny))).iter() |> List.from_iter
      sizes.map(|size| {
        (minx, miny, size)
      })
    })
  })
  
  # which frames have trees in the corners?
  upright_square_count = frames.count_if(|(minx, miny, size)| {
    maxx = minx + size
    maxy = miny + size
    [(minx, miny), (minx, maxy), (maxx, miny), (maxx, maxy)]
      .all(|(x, y)| at_square(grid, x, y) == Tree)
  })
  Stdout.line!(upright_square_count.to_str())?

  # which frames have sets of trees tracing along the edges?
  reclined_square_count = frames.fold(0, |acc, (minx, miny, size)| {
    maxx = minx + size
    maxy = miny + size
    offsets = (0..<size).iter() |> List.from_iter
    acc + offsets.count_if(|offset| {
      [(minx + offset, miny), (maxx, miny + offset), (maxx - offset, maxy), (minx, maxy - offset)]
        .all(|(x, y)| at_square(grid, x, y) == Tree)
    })
  })
  Stdout.line!(reclined_square_count.to_str())?
  
  Ok({})
}
