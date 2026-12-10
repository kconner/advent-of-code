import "9.test.txt" as test_input : Str
import "9.txt" as input : Str

Coords : (I64, I64)

parse : Str -> Dict(Coords, U8)
parse = |text| { 
	text.trim_end().split_on("\n")
		.map_with_index(|list, r|
			list.iter_utf8()
				|> List.from_iter
				.map_with_index(|cell, c|
					((r.to_i64_wrap(), c.to_i64_wrap()), cell)
				)
		)
		.join()
		|> Dict.from_list
}

# we can take multiple passes trying to deduce everything
# stop when a scan makes no progress
# collect the coords of . values in a set
# scan over set and match on the items up, down, left, right
# if we know enough to deduce, return a new u8, otherwise err unknown
# match on the result. ok -> write it, remove from set, yes we made progress
# err unknown -> leave it, retry next scan

cell_options : Dict(Coords, U8), Coords -> Set(U8)
cell_options = |grid, (r, c)| {
	n_cell = grid.get((r - 1, c)) ?? '#'
	e_cell = grid.get((r, c + 1)) ?? '#'
	s_cell = grid.get((r + 1, c)) ?? '#'
	w_cell = grid.get((r, c - 1)) ?? '#'

	$opts : Set(U8)
	var $opts = ['-', '|', 'L', 'F', 'J', '7'] |> Set.from_list

	match n_cell {
		'|' | 'F' | '7' => {
			$opts = $opts.intersection(['|', 'L', 'J'] |> Set.from_list)
		}
		'#' | '-' | 'L' | 'J' => {
			$opts = $opts.intersection(['-', 'F', '7'] |> Set.from_list)
		}
		'.' => {}
		_ => { dbg "bad cell" }
	}
	
	match e_cell {
		'-' | '7' | 'J' => {
			$opts = $opts.intersection(['-', 'F', 'L'] |> Set.from_list)
		}
		'#' | '|' | 'F' | 'L' => {
			$opts = $opts.intersection(['|', '7', 'J'] |> Set.from_list)
		}
		'.' => {}
		_ => { dbg "bad cell" }
	}
	
	match s_cell {
		'|' | 'L' | 'J' => {
			$opts = $opts.intersection(['|', 'F', '7'] |> Set.from_list)
		}
		'#' | '-' | 'F' | '7' => {
			$opts = $opts.intersection(['-', 'L', 'J'] |> Set.from_list)
		}
		'.' => {}
		_ => { dbg "bad cell" }
	}
	
	match w_cell {
		'-' | 'F' | 'L' => {
			$opts = $opts.intersection(['-', '7', 'J'] |> Set.from_list)
		}
		'#' | '|' | '7' | 'J' => {
			$opts = $opts.intersection(['|', 'F', 'L'] |> Set.from_list)
		}
		'.' => {}
		_ => { dbg "bad cell" }
	}

	$opts
}

deduce : Dict(Coords, U8), Coords -> Try(U8, [Unknown, Invalid])
deduce = |grid, coords| {
	opts = cell_options(grid, coords)
	
	match opts.len() {
		0 => Err(Invalid)
		1 => Ok(opts.fold_until('.', |_, v| Break(v)))
		_ => Err(Unknown)
	}
}

deduce_all : Dict(Coords, U8) -> Try(Dict(Coords, U8), [Invalid])
deduce_all = |grid| {
	var $g = grid
	var $coords_to_solve = $g.iter()
		.keep_if(|(_, v)| v == '.')
		.map(|(k, _)| k)
		|> Set.from_iter

	var $progressed = True
	while $progressed {
		$progressed = False

		for coords in $coords_to_solve {
			match deduce($g, coords) {
				Ok(cell) => {
					$g = $g.insert(coords, cell)
					$coords_to_solve = $coords_to_solve.remove(coords)
					$progressed = True
				}
				Err(Unknown) => {}
				Err(Invalid) => {
					dbg coords
					dbg "no options"
				}
			}
		}
	}

	Ok($g)
}

# part 2: i factored to find the options for a coord
# and i printed the result of deduce-all
# so now we have a search space to plumb
# 
# the number of unsolved cells is 1684, less than a tenth of the grid
# and the number of options for each is between 2 and 6, so branching factor ~4
# oh 4^1684 is gargantuan
# 
# but anyway naively how can we search
# we can pick any solved spot, follow its trail, and count length
# stop when back at the start and the length is the whole grid minus any #s
# 
# when the next cell is known, just go along the path
# don't put anything on the stack, this is the tail call optimization
# 
# when the cell is not solved, consider its options based on your direction
# if there are none, rewind to the last branching place
# 
# oh that means the branching factor is between 0 and 3, average 1.5?
# so 1.5^1684 is … still huge. 3^296
# i still might try it to see how long it takes on the small puzzle
# 
# anyway, this has to be iterative so map cell options to pair with the state
# then loop with the first option after pushing or enqueueing the rest
# 
# is that enough?

cell_print_time : (Coords, U8) -> I64
cell_print_time = |((r, c), cell)| {
	position_factor = 1 + r + c * 1000
	
	base_print_time = match cell {
		'|' => 2
		'-' => 3
		'F' => 5
		'7' => 7
		'L' => 11
		'J' => 13
		_ => 0
	}

	base_print_time * position_factor
}

grid_print_time : Dict(Coords, U8) -> I64
grid_print_time = |grid| {
	grid.iter().map(cell_print_time).sum()
}

echo_grid! = |grid| {
	echo!("\n")
	for r in 0..<140 {
		for c in 0..<140 {
			echo!([grid.get((r, c))?] |> Str.from_utf8()?)
		}
		echo!("\n")
	}
	echo!("\n")

	Ok({})
}

main! = |_args| {
    grid = parse(input)
    
    p1 = grid |> deduce_all()? |> grid_print_time
    echo!("${p1.to_str()}\n")

    _ = grid |> echo_grid!()
    _ = grid |> deduce_all()? |> echo_grid!()
    
    p2 = grid |> deduce_all()? |> grid_print_time
    echo!("${p2.to_str()}\n")
    
	Ok({})
}
