import "10.test.txt" as test_input : Str
import "10.txt" as input : Str

Coords : (I64, I64)

parse : Str -> List(Dict(Coords, U8))
parse = |text| { 
	text.trim_end().split_on("\n\n")
		.map(|para| para.split_on("\n")
			.map_with_index(|list, r|
				list.iter_utf8()
				|> List.from_iter
				.map_with_index(|cell, c|
					((r.to_i64_wrap(), c.to_i64_wrap()), cell)
				)
			)
			.join()
			|> Dict.from_list
		)
}

cell_locations : Dict(Coords, U8), U8 -> Set(Coords)
cell_locations = |region, cell| {
	region
		.iter()
		.keep_if(|(_, c)| c == cell)
		.map(|(coords, _)| coords)
		|> Set.from_iter
}

adjacent : Coords -> Set(Coords)
adjacent = |(r, c)| {
	[(r + 1, c), (r - 1, c), (r, c + 1), (r, c - 1)].iter() |> Set.from_iter
}

bot_steps : Set(Coords), Set(Coords), Coords -> U64
bot_steps = |goals, paths, start| {
	var $current = Set.single(start)
	var $remaining_paths = paths
	var $steps = 0

	while $current.intersection(goals).is_empty() {
		$current = $current.iter()
			.fold(Set.empty(), |acc, coords| acc.union(adjacent(coords)) )
			.intersection($remaining_paths)
		$remaining_paths = $remaining_paths.difference($current)
		$steps = $steps + 1
	}

	$steps
}

region_steps : Dict(Coords, U8) -> U64
region_steps = |region| {
	goals = cell_locations(region, 'S')
	paths = cell_locations(region, '.').union(goals)
	
	cell_locations(region, '@')
		.iter()
		.map(|start| bot_steps(goals, paths, start))
		.fold(0, U64.plus)
}

# part 2:
# now revisiting a square will have to be allowed
# but, after moving, don't immediately move the opposite direction. no point
# still have to do it breadthwise for minimum moves
# 
# current isn't just all possible coords reachable at this time step
# current is a set of tuple:
# coords,
# last direction moved,
# … maybe that's all.
# 
# instead of adjacent, get next current positions if you took each of 3 moves
# that means if that cell is not a path, coords doesn't move

Direction : [N, E, S, W]

next_moves : Set(Coords), (Direction, List(Coords)) -> List((Direction, List(Coords)))
next_moves = |paths, (d, froms)| {
	to_n = (N, froms.map(|from| {
		(r, c) = from
		to = (r - 1, c)
		if (paths.contains(to)) to else from
	}))
	to_e = (E, froms.map(|from| {
		(r, c) = from
		to = (r, c + 1)
		if (paths.contains(to)) to else from
	}))
	to_s = (S, froms.map(|from| {
		(r, c) = from
		to = (r + 1, c)
		if (paths.contains(to)) to else from
	}))
	to_w = (W, froms.map(|from| {
		(r, c) = from
		to = (r, c - 1)
		if (paths.contains(to)) to else from
	}))

	match d {
		N => [to_n, to_e, to_w]
		E => [to_n, to_e, to_s]
		S => [to_e, to_s, to_w]
		W => [to_n, to_s, to_w]
	}
}

team_steps : Set(Coords), Set(Coords), Set(Coords) -> U64
team_steps = |goals, paths, starts| {
	$current : Set((Direction, List(Coords)))
	var $current = Set.single((S, starts.iter() |> List.from_iter))
	$visited : Set((Direction, List(Coords)))
	var $visited = Set.empty()
	var $steps = 0

	while !$current.fold(False, |acc, (_, coords)|
		acc or coords.all(|c| goals.contains(c))
	) {
		$visited = $visited.union($current)
		$current = $current.iter()
			.fold(Set.empty(), |acc, (d, froms)|
				acc.union(
					next_moves(paths, (d, froms))
						.iter()
						.drop_if(|(_, tos)| tos == froms)
						|> Set.from_iter()
				)
			)
			.difference($visited)
		$steps = $steps + 1
		dbg ($steps, $current.len())
	}

	$steps
}

region_team_steps : Dict(Coords, U8) -> U64
region_team_steps = |region| {
	goals = cell_locations(region, 'S')
	starts = cell_locations(region, '@')
	paths = cell_locations(region, '.').union(goals).union(starts)
	
	team_steps(goals, paths, starts)
}

main! = |_args| {
    regions = parse(input)
    
    p1 = regions
	    .map(region_steps)
	    .fold(1, U64.times)
    echo!("${p1.to_str()}\n")

    p2 = regions
	    .map(region_team_steps)
	    .fold(1, U64.times)
    echo!("${p2.to_str()}\n")
    
	Ok({})
}
