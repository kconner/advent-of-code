import "7.test.txt" as test_input : Str
import "7.txt" as input : Str

# givens:
# DEPENDENT is at xx,yy

# derivatives:
# DEPENDENT is +-xx,yy from DEPENDENCY
# DEPENDENT is between DEPENDENCY and DEPENDENCY

# instructions are a dict of name to expression

# evaluate dict.get(SHOVEL)

Coords : (I64, I64)

Alias : Str

Expression : [Literal(Coords), Offset(Alias, Coords), Between(Alias, Alias)]

parse : Str -> Try((Str, Expression), [Unknown, BadNumStr])
parse = |line| {
	match line {
		"${key} is at ${x},${y}" => Ok((key, Literal((I64.from_str(x)?, I64.from_str(y)?))))
		"${key} is ${x},${y} from ${other}" => Ok((key, Offset(other, (I64.from_str(x)?, I64.from_str(y)?))))
		"${key} is between ${first} and ${second}" => Ok((key, Between(first, second)))
		_ => Err(Unknown)
	}
}

eval : Dict(Str, Expression), Str -> Try(Coords, [NoSuchVariable(Str)])
eval = |env, v| {
	match env.get(v) {
		Err(KeyNotFound) => Err(NoSuchVariable(v))
		Ok(Literal(pos)) => Ok(pos)
		Ok(Offset(from_var, pos)) => {
			from = eval(env, from_var)?
			Ok((from.0 + pos.0, from.1 + pos.1))
		}
		Ok(Between(first_var, second_var)) => {
			first = eval(env, first_var)?
			second = eval(env, second_var)?
			Ok((((first.0 + second.0) / 2), ((first.1 + second.1) / 2)))
		}
	}
}

main! = |_args| {
	env = input.trim_end().split_on("\n")
		.map_try(parse)?
		|> Dict.from_list
	dbg eval(env, "SHOVEL")

	x : List(U64)
	x = ((0)..<10).iter().collect()
	dbg x

	echo!("${Str.inspect(1)}\n")

	echo!("${Str.inspect(2)}\n")

	Ok({})
}
