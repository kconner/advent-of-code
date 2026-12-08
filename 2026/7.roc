import "7.test.txt" as test_input : Str
import "7.txt" as input : Str

# givens:
# DEPENDENT is at xx,yy

# derivatives:
# DEPENDENT is +-xx,yy from DEPENDENCY
# DEPENDENT is between DEPENDENCY and DEPENDENCY

# instructions are a dict of variable name to expression

# evaluate dict.get(SHOVEL)

Coords : (I64, I64)

Name : Str

Expression : [Literal(Coords), Offset(Name, Coords), Between(Name, Name)]

Equation : (Name, Expression)

parse : Str -> Try(Equation, [Unknown, BadNumStr])
parse = |line| {
	match line {
		"${subject} is at ${x},${y}" => Ok((subject, Literal((I64.from_str(x)?, I64.from_str(y)?))))
		"${subject} is ${x},${y} from ${other}" => Ok((subject, Offset(other, (I64.from_str(x)?, I64.from_str(y)?))))
		"${subject} is between ${first} and ${second}" => Ok((subject, Between(first, second)))
		_ => Err(Unknown)
	}
}

eval_forward : Dict(Name, Expression), Name -> Try(Coords, [NoSuchVariable(Str)])
eval_forward = |environment, name| {
	match environment.get(name) {
		Err(KeyNotFound) => Err(NoSuchVariable(name))
		Ok(Literal(coords)) => Ok(coords)
		Ok(Offset(from_name, difference)) => {
			from = eval_forward(environment, from_name)?
			Ok((from.0 + difference.0, from.1 + difference.1))
		}
		Ok(Between(first_name, second_name)) => {
			first = eval_forward(environment, first_name)?
			second = eval_forward(environment, second_name)?
			Ok(((first.0 + second.0) / 2, (first.1 + second.1) / 2))
		}
	}
}

related_names : Equation -> List(Name)
related_names = |(subject, expression)| {
	match expression {
		Literal(_) => [subject]
		Offset(other, _) => [subject, other]
		Between(first, second) => [subject, first, second]
	}
}

related_equations_by_name : Iter(Equation) -> Dict(Str, List(Equation))
related_equations_by_name = |equations| {
    equations
		.map(|eq| (related_names(eq), eq))
		.fold(Dict.empty(), |acc, (vars, eq)| {
			vars.fold(acc, |a, n|
			    a.update(n, |existing|
					match existing {
					    Err(Missing) => Ok([eq])
						Ok(eqs) => Ok(eqs.append(eq))
					}
				)
			)
		})
}

solve : Dict(Name, List(Equation)), Dict(Name, Coords), Set(Name), Name -> Try((Dict(Name, Coords), Coords), [NoRelatedEquations(Name), ListWasEmpty, UnrelatedEquation])
solve = |related_equations, solved, visiting, name| {
    match solved.get(name) {
        Ok(coords) => Ok((solved, coords))
        Err(KeyNotFound) => {
            more_visiting = visiting.insert(name)
            related = related_equations.get(name) ? |_| NoRelatedEquations(name)
            # todo: could do bfs with all candidates?
            var $result = Err(ListWasEmpty)
            
            dbg more_visiting
            dbg related
            
            for equation in related {
                dbg equation
                
                $result = match equation {
                    (_, Literal(coords)) =>
                        Ok((solved.insert(name, coords), coords))
                    (n, Offset(from_name, difference)) if n == name and !visiting.contains(from_name) => {
                        (more_solved, from) = solve(related_equations, solved, more_visiting, from_name)?
                        coords = (from.0 + difference.0, from.1 + difference.1)
                        Ok((more_solved.insert(name, coords), coords))
                    }
                    (to_name, Offset(n, difference)) if n == name and !visiting.contains(to_name) => {
                        (more_solved, to) = solve(related_equations, solved, more_visiting, to_name)?
                        coords = (to.0 - difference.0, to.1 - difference.1)
                        Ok((more_solved.insert(name, coords), coords))
                    }
                    (n, Between(first_name, second_name)) if n == name and !visiting.contains(first_name) and !visiting.contains(second_name) => {
                        (more_solved, first) = solve(related_equations, solved, more_visiting, first_name)?
                        (even_more_solved, second) = solve(related_equations, more_solved, more_visiting, second_name)?
                        coords = ((first.0 + second.0) / 2, (first.1 + second.1) / 2)
                        Ok((even_more_solved.insert(name, coords), coords))
                    }
                    (midpoint_name, Between(n, far_name)) if n == name and !visiting.contains(far_name) and !visiting.contains(midpoint_name) => {
                        (more_solved, far) = solve(related_equations, solved, more_visiting, far_name)?
                        (even_more_solved, midpoint) = solve(related_equations, more_solved, more_visiting, midpoint_name)?
                        coords = (midpoint.0 * 2 - far.0, midpoint.1 * 2 - far.1)
                        Ok((even_more_solved.insert(name, coords), coords))
                    }
                    (midpoint_name, Between(far_name, n)) if n == name and !visiting.contains(far_name) and !visiting.contains(midpoint_name) => {
                        (more_solved, far) = solve(related_equations, solved, more_visiting, far_name)? 
                        (even_more_solved, midpoint) = solve(related_equations, more_solved, more_visiting, midpoint_name)?
                        coords = (midpoint.0 * 2 - far.0, midpoint.1 * 2 - far.1)
                        Ok((even_more_solved.insert(name, coords), coords))
                    }
                    _ => {
                        dbg "Unrelated"
                        Err(UnrelatedEquation)
                    }
                }
                
                if $result != Err(UnrelatedEquation) break
            }
            
            $result
        }
    }
}

# ok new approach.
# solved dict is still needed
# bfs-ishly enqueue all the equations to process 
# an equation is solvable if it has one term unsolved
# 
# consider each equation from the same six expression lenses, but instead of
# looking for a particular name ond others not visited, look for the one term
# to be unsolved and the others solved.
# 
# run over the queue whole while x is unsolved.
# 
# in one run, look at each queued equation. match. solving cases should
# save the result and remove the equation from the next run.

solve_iteratively : Iter(Equation), Name -> Try(Coords, [KeyNotFound])
solve_iteratively = |equations, goal_name| {
    $solved : Dict(Name, Coords)
    var $solved = Dict.empty()
    $queue : List(Equation)
    var $queue = equations.collect()
    $to_drop : Set(Equation)
    var $to_drop = Set.empty()

    while $solved.get(goal_name) == Err(KeyNotFound) {
        dbg $queue.len()
        for equation in $queue.iter() {
            drop = match equation {
                (name, Literal(coords)) => {
                    $solved = $solved.insert(name, coords)
                    True
                }
                (to_name, Offset(from_name, difference)) => {
                    match ($solved.get(to_name), $solved.get(from_name)) {
                        (Err(_), Err(_)) => False
                        (Ok(_), Ok(_)) => True
                        (Err(_), Ok(from)) => {
                            dbg equation
                            $solved = $solved.insert(
                                to_name,
                                (from.0 + difference.0, from.1 + difference.1)
                            )
                            True
                        }
                        (Ok(to), Err(_)) => {
                            dbg equation
                            $solved = $solved.insert(
                                from_name,
                                (to.0 - difference.0, to.1 - difference.1)
                            )
                            True
                        }
                    }
                }
                (midpoint_name, Between(first_name, second_name)) => {
                    match ($solved.get(midpoint_name), $solved.get(first_name), $solved.get(second_name)) {
                        (_, Err(_), Err(_))
                            | (Err(_), Ok(_), Err(_))
                            | (Err(_), Err(_), Ok(_)) => False
                        (Ok(_), Ok(_), Ok(_)) => True
                        (Err(_), Ok(first), Ok(second)) => {
                            dbg equation
                            $solved = $solved.insert(
                                midpoint_name,
                                ((first.0 + second.0) / 2, (first.1 + second.1) / 2)
                            )
                            True
                        }
                        (Ok(midpoint), Err(_), Ok(second)) => {
                            dbg equation
                            $solved = $solved.insert(
                                first_name,
                                (midpoint.0 * 2 - second.0, midpoint.1 * 2 - second.1)
                            )
                            True
                        }
                        (Ok(midpoint), Ok(first), Err(_)) => {
                            dbg equation
                            $solved = $solved.insert(
                                second_name,
                                (midpoint.0 * 2 - first.0, midpoint.1 * 2 - first.1)
                            )
                            True
                        }
                    }
                }
            }

            if drop {
                dbg $solved
                $to_drop = $to_drop.insert(equation)
            }
        }

        if $to_drop.is_empty() {
            dbg "--busted--"
            dbg $queue
            dbg $solved
            break
        }
        
        $queue = $queue.drop_if(|eq| $to_drop.contains(eq))
        $to_drop = Set.empty()
    }

    $solved.get(goal_name)
}

# welp that's also not it.
# i tried to solve each equation in turn
# but it's not solvable by substitution
# which means this is a system of equations
# solve it twice, once for .x and once for .y
# how is it defined?
# 
# a sparse matrix
# 
# literal means name = x:
#   1*name + 0*foo + 0*bar… = name's x coord
# offset means to = from + difference:
#   1*to + -1*from + 0*foo + 0*bar… = difference
# between means midpoint =
#   0.5*first + 0.5*second: 1*midpoint - 0.5*first - 0.5*second + 0*foo + 0*bar… = 0
# 
# each row and column is for a variable
# how do you do this again, isn't that n^3? 480M operations
# 
# ok i found my numerical methods homework from 2003
# gaussian elimination!
# 
# in matlab it was:
# for k= 1 to n-1
#    for i= k+1 to n
#       for j= k to n [or n+1 if augmented, right?]
#          a(i,j)= aij - (aik/akk) * akj
#       end
#    end
# end
# 
# what's that mean…
# 
# k=all but last row
#  i=rest of the rows, so taking all pairs of rows
#   j=columns from the diagonal to the right?
#    from a[i,j] deduct a[i,k] / a[k,k] * a[k,j]
#    which encodes a row operation to simulify row i
#    seeking 0s, then 1 on the diagonal, and
# 
# so once that's done we've isolated the last row
# i think, to solve for shovel or x
# we can just put that equation last
# and then it eliminates to 0 0 0 … 1 const
# read the corner number

# gather all the names
# relocate the goal name to the end
# make a dict of column coefficient index by name
# augmenting constant index = name count
# for each component (x and y), make a matrix
# rows = name count, columns = name count + 1
# init to all zeros
# each equation gets a row
# > shoot, how many unique names and how many equations? will this be square + 1 column?
# anyway, for an equation set the coefficients
# for its names and constant
# then loop over k, i, j, updating a row at a time

# is that it?

main! = |_args| {
	equations = input.trim_end().split_on("\n")
		.map_try(parse)?
		.iter()

	shovel_location = equations
		|> Dict.from_iter
		|> eval_forward("SHOVEL")?
	echo!("${shovel_location.0.to_str()},${shovel_location.1.to_str()}\n")
	
	# x_location = equations
 #    	|> related_equations_by_name
 #        |> solve(Dict.empty(), Set.empty(), "X")?
 #        .1
	# echo!("${x_location.0.to_str()},${x_location.1.to_str()}\n")

	x_location = equations
        |> solve_iteratively("X")?
	echo!("${x_location.0.to_str()},${x_location.1.to_str()}\n")

	Ok({})
}
