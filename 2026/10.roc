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

adjacent : Coords -> List(Coords)
adjacent = |(x, y)| {
	[(x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)]
}

bot_steps : Set(Coords), Set(Coords), Coords -> U64
bot_steps = |goals, paths, start| {
	var $current = Set.single(start)
	var $remaining_paths = paths.union(goals)
	var $steps = 0

	while $current.intersection(goals).is_empty() {
		$current = $current.iter()
			|> List.from_iter
			.join_map(adjacent)
			|> Set.from_list
			.intersection($remaining_paths)
		$remaining_paths = $remaining_paths.difference($current)
		$steps = $steps + 1
	}

	$steps
}

region_steps : Dict(Coords, U8) -> U64
region_steps = |region| {
	goals = cell_locations(region, 'S')
	paths = cell_locations(region, '.')
	
	cell_locations(region, '@')
		.iter()
		.map(|start| bot_steps(goals, paths, start))
		.fold(0, U64.plus)
}

main! = |_args| {
    regions = parse(input)
    
    p1 = regions
	    .map(region_steps)
	    .fold(1, U64.times)
    echo!("${p1.to_str()}\n")

    p2 = 2
    echo!("${p2.to_str()}\n")
    
	Ok({})
}
