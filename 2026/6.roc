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
  # visited should start as Dict.empty
  var $vis = visited.insert(from_light, True)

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
    .fold((Dict.empty(), corner_light), |pair, _| catty_corner(wires, pair))
    .1
}

main! = |_args| {
  input = Path.read_utf8!("6.txt")?
  wires = input.trim_end().split_on("\n")
    .fold(Dict.empty(), insert_wires)

  center = center_light(wires)
  Stdout.line!(center.to_str())?

  Stdout.line!(2.to_str())?

  Ok({})
}
