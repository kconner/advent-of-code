import "8.test.txt" as test_input : Str
import "8.txt" as input : Str

# seed is step 1 input
# for step n,
# concat to the string
# the reverse of the substring from one-based letter n of length n
# 
# i bet you can compute a lookup address rather than expanding the string
# 
# but 1506 isn't too long.

as_zero_based : U64 -> U64
as_zero_based = |one_based_index| {
    one_based_index - 1
}

parse : Str -> Try((List(U8), U64, U64), [Invalid, BadNumStr])
parse = |i| { 
    match i {
        "Seed: ${s}\nPassword start: ${ps}\nPassword length: ${pl}\n" =>
            Ok((
                s.iter_utf8().collect(),
                U64.from_str(ps)?,
                U64.from_str(pl)?
            ))
        _ => Err(Invalid)
    }
}

pattern_up_to : List(U8), U64 -> List(U8)
pattern_up_to = |seed, min_length| {
    var $pattern = seed
    
    var $one_based_index = 1
    while $pattern.len() < min_length {
        $pattern = $pattern.concat(
            $pattern.sublist({
                start: $one_based_index |> as_zero_based,
                len: $one_based_index
            })
            .rev()
        )
        
        $one_based_index = $one_based_index + 1
    }

    $pattern
}

pattern_segment : List(U8), U64, U64 -> List(U8)
pattern_segment = |seed, password_start, password_length| {
    pattern_up_to(seed, password_start + password_length)
        .sublist({
            start: password_start |> as_zero_based,
            len: password_length
        })
}

main! = |_args| {
    (seed, password_start, password_length) = parse(input)?    
    segment = pattern_segment(seed, password_start, password_length)
        |> Str.from_utf8()?
    echo!("${segment}\n")
    
	Ok({})
}
