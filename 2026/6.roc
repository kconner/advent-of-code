app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

import pf.Path
import pf.Stdout

light_list = |str| {
  match str {
    "${first},${rest}" => [first].concat(light_list(rest))
    only => [only]
  }
}

insert_wires = |dict, line| {
  (from_light, to_lights) = match line {
    "${from}-${to}" => (
      from |> I64.from_str() ?? -1,
      light_list(to).map(|s| I64.from_str(s) ?? -1)
    )
    _ => (-1, [])
  }
  
  dict
    .update(from_light, |existing| {
      match existing {
        Ok(lights) => Ok(lights.concat(to_lights))
        Err(Missing) => Ok(to_lights)
      }
    })
    |> to_lights.fold(|acc, to| {
      acc.update(to, |existing| {
        match existing {
          Ok(lights) => Ok(lights.append(from_light))
          Err(Missing) => Ok([from_light])
        }
      })
    })
}

# to find a corner, find any light with only two connections.
any_corner = |wires| {
  wires.fold_until(-1, |acc, from_light, to_lights| {
    if (to_lights.len() == 2) Break(from_light) else Continue(acc)
  })
}

# to step diagonally, identify the two new connected lights and their other
# commonly connected light
# to step again, identifying the two new connected lights means discarding the
# visited connected lights
catty_corner = |wires, (visited, from_light)| {
  var $vis = visited

  # throwing bounds checks to the wind because i haven't understood how to make
  # them less painful than a silent failure
  adjacent_lights = (wires.get(from_light) ?? [])
    .drop_if(|l| $vis.contains(l))

  for light in adjacent_lights {
    $vis = $vis.insert(light, True)
  }
  
  adjacent_adjacent_lights = adjacent_lights.map(|light|
    (wires.get(light) ?? []).drop_if(|l| $vis.contains(l))
  )
  
  lights_from_a = adjacent_adjacent_lights.first() ?? []
  lights_from_b = adjacent_adjacent_lights.last() ?? []
  
  diagonal_light = lights_from_a
    .keep_if(|item| lights_from_b.contains(item))
    .first() ?? -1
  
  $vis = $vis.insert(diagonal_light, True)

  ($vis, diagonal_light)
}

# what is the id of the light which is exactly in the middle of the grid?

# find a corner, then with its two connections,
# find the item which is catty-corner,
# moving in N steps toward the center and return the ID found there
# N should equal half of one less than the number of lights on a side
# which is also the number of wires on a side
# the number of lights on a side is the square root of the number of lights
center_light = |wires| {
  corner_light = any_corner(wires)
  side_length = wires.keys().len().to_f64().sqrt().round_to_i64_try() ?? -1
  steps = (side_length - 1) / 2

  ((0 ..< steps).iter() |> List.from_iter)
    .fold((Dict.single(corner_light, True), corner_light), |pair, _| catty_corner(wires, pair))
    .1
}

# determine positions for the grid as xy, then orient the texture on it

# major loop: row to row
# minor loop: column to column
# 
# if the corner is 4, then 1 is +row, 9 is +column
# 
# given 4 is a corner,
# first row:
#   start with [[4, 1]]
#   expand to [[4, 1], [9, 6]]
#     9 is only path from 4
#     more than one path 9, but 6 is common between 9 and 1
#   expand to [[4, 1], [9, 6], [2, 5]]
#     2 is only path from 9
#     5 is only path from 2
#   try to expand, but there are no paths from 2
# next row:
#   deepen to [[4, 1, 3], [9, 6], [2, 5]]
#     3 is only path from 1
#   deepen to [[4, 1, 3], [9, 6, 8], [2, 5]]
#     8 is only path from 6
#   deepen to [[4, 1, 3], [9, 6, 8], [2, 5, 7]]
#     7 is only path from 5
# next row:
#   no more paths from 3
#   stop

light_grid = |wires| {
  corner_light = any_corner(wires)
  var $vis = Dict.single(corner_light, True)

  # pick one connection as the column axis
  next_row_light = (wires.get(corner_light) ?? []).first() ?? -1
  $vis = $vis.insert(next_row_light, True)

  var $columns = [(corner_light, next_row_light)]
  
  var $next_column_light = (wires.get(($columns.last() ?? (-1, -1)).0) ?? [])
    .drop_if(|l| $vis.contains(l))
    .first() ?? -1
  $vis = $vis.insert($next_column_light, True)
  
  # fill out the first two rows with common diagonals
  while $next_column_light != -1 {
    last_row_light = ($columns.last() ?? (-1, -1)).1
    
    adjacent_adjacent_lights = [last_row_light, $next_column_light].map(|light|
      (wires.get(light) ?? []).drop_if(|l| $vis.contains(l))
    )
    
    lights_from_a = adjacent_adjacent_lights.first() ?? []
    lights_from_b = adjacent_adjacent_lights.last() ?? []
    
    diagonal_light = lights_from_a
      .keep_if(|item| lights_from_b.contains(item))
      .first() ?? -1
    $vis = $vis.insert(diagonal_light, True)
    
    $columns = $columns.append(($next_column_light, diagonal_light))
    
    $next_column_light = (wires.get(($columns.last() ?? (-1, -1)).0) ?? [])
      .drop_if(|l| $vis.contains(l))
      .first() ?? -1
    $vis = $vis.insert($next_column_light, True)
  }

  var $grid = $columns.map(|(top, next)| [top, next])

  # fill the rest of the rows with each column's only remaining wire
  while !(wires.get(($grid.first() ?? []).last() ?? -1) ?? []).drop_if(|l| $vis.contains(l)).is_empty() {
    for column in 0..<$grid.len() {
      lights = $grid.get(column) ?? []
      
      next_light = (wires.get(lights.last() ?? -1) ?? [])
        .drop_if(|l| $vis.contains(l)).first() ?? -1
      $vis = $vis.insert(next_light, True)
      
      $grid = $grid.set(column, lights.append(next_light)) ?? []
    }
  }

  $grid
}

# need to gather texcoords as a dict from light to rc

# the lights are a raster display
# a, b, c, are projected vertices
# 2026 is a fragment being shaded
# bilinearly interpolate its texcoord
# how does that work again?
# uvs are given for a, b, c
# discover them for xy
# project 2026 onto AB and AC
# A, B, and C's uvs are known
# 2026 = A + (B-A) * u + (C-A) * v
#   = (1-u-v)*A + u*B + u*C
# 
# hold on is this even rotated or scaled at all

# A.xy = 13, 4
# B.xy = 31, 33
# C.xy = 4, 9
# B-A.xy = 18, 29
# C-A.xy = -9, 5

# A.uv = 47, 30
# B.uv = 29, 59
# C.uv = 56, 35
# B-A.uv = -18, 29
# C-A.uv = 9, 5

# lol no it's upright. 
# 2026.xy = 27, 28
# 2026-A.xy = 14, 24
# 2026-B.xy = -4, -5
# 2026-A.uv = -14, 24
# 2026-B.uv = 4, -5
# 2026.uv = 33,54

light_xy = |grid, light| {
  x = grid.find_first_index(|c| c.contains(light)) ?? 999
  y = (grid.get(x) ?? []).find_first_index(|l| l == light) ?? 999
  (x, y)
}

main! = |_args| {
  input = Path.read_utf8!("6.txt")?
  wires = input.trim_end().split_on("\n")
    .fold(Dict.empty(), insert_wires)

  center = center_light(wires)
  Stdout.line!(center.to_str())?

  grid = light_grid(wires)
  for light in [1, 2, 3, 2026] {
    (x, y) = light_xy(grid, light)
    Stdout.line!("${x.to_str()}, ${y.to_str()}")?
  }

  # for row in grid {
  #   for item in row {
  #     Stdout.write!("${item.to_str()}, ")?
  #   }
  #   Stdout.line!("")?
  # }
  
  Ok({})
}
