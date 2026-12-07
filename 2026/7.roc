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

main! = |_args| {
	equations = input.trim_end().split_on("\n")
		.map_try(parse)?
		.iter()

	shovel_location = equations
		|> Dict.from_iter
		|> eval_forward("SHOVEL")?
	echo!("${shovel_location.0.to_str()},${shovel_location.1.to_str()}\n")

	x_location = equations
    	|> related_equations_by_name
        |> solve(Dict.empty(), Set.empty(), "X")?
        .1
	echo!("${x_location.0.to_str()},${x_location.1.to_str()}\n")

	Ok({})
}
