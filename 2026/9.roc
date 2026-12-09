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

deduce : Dict(Coords, U8), Coords -> Try(U8, [Unknown])
deduce = |grid, (r, c)| {
	n_cell = grid.get((r - 1, c)) ?? '#'
	e_cell = grid.get((r, c + 1)) ?? '#'
	s_cell = grid.get((r + 1, c)) ?? '#'
	w_cell = grid.get((r, c - 1)) ?? '#'

	n = match n_cell {
		'|' | 'F' | '7' => Connected
		'#' | '-' | 'L' | 'J' => Blocked
		'.' => Unknown
		_ => {
			dbg "bad cell"
			Unknown
		}
	}
	
	e = match e_cell {
		'-' | '7' | 'J' => Connected
		'#' | '|' | 'F' | 'L' => Blocked
		'.' => Unknown
		_ => {
			dbg "bad cell"
			Unknown
		}
	}
	
	s = match s_cell {
		'|' | 'L' | 'J' => Connected
		'#' | '-' | 'F' | '7' => Blocked
		'.' => Unknown
		_ => {
			dbg "bad cell"
			Unknown
		}
	}
	
	w = match w_cell {
		'-' | 'F' | 'L' => Connected
		'#' | '|' | '7' | 'J' => Blocked
		'.' => Unknown
		_ => {
			dbg "bad cell"
			Unknown
		}
	}
	
	match (n, e, s, w) {
		(_, Connected, _, Connected) | (Blocked, _, Blocked, _) => Ok('-')
		(Connected, _, Connected, _) | (_, Blocked, _, Blocked) => Ok('|')
		(Connected, Connected, _, _) | (_, _, Blocked, Blocked) => Ok('L')
		(_, Connected, Connected, _) | (Blocked, _, _, Blocked) => Ok('F')
		(_, _, Connected, Connected) | (Blocked, Blocked, _, _) => Ok('7')
		(Connected, _, _, Connected) | (_, Blocked, Blocked, _) => Ok('J')
		_ => Err(Unknown)
	}
}

solve : Dict(Coords, U8) -> Try(Dict(Coords, U8), [Invalid])
solve = |grid| {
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
			}
		}
	}

	Ok($g)
}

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

main! = |_args| {
    grid = parse(input)
    
    p1 = grid |> solve()? |> grid_print_time
    echo!("${p1.to_str()}\n")

    # echo!("${2}\n")
    
	Ok({})
}
