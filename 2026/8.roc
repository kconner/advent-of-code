import "8.test.txt" as test_input : Str
import "8.txt" as input : Str

as_zero_based : U64 -> U64
as_zero_based = |one_based_index| {
    one_based_index - 1
}

parse : Str -> Try((List(U8), U64, U64), [Invalid, BadNumStr])
parse = |i| { 
    match i {
        "Seed: ${s}\nPassword start: ${ps}\nPassword length: ${pl}\n" => {
            dbg U64.from_str(pl) # Roc 0.1.0 fails with BadNumStr if I don't
            Ok((
                s.iter_utf8().collect(),
                U64.from_str(ps)?,
                U64.from_str(pl)?
            ))
        }
        _ => Err(Invalid)
    }
}

# part 2, yeah, thought so
# so you should be able to take a substring index and map it into the space
# i think there's a recursive explicit formula solution. somehow
# let's see. the in-seed index of a character given an outer index is
# if it's within the seed, the same index.
# if it's after the seed, well,
# subtract the seed width.
# subtract 1. subtract 2. subtract 3. etc
# which additional segment are we in, and what's our offset within it?
# we can compute the address we were reflected from, then recurse to get that.
# hell of a recursion step

index_in_seed : U64, U64 -> U64
index_in_seed = |seed_length, index| {
    # dbg "find ${index.to_str()}"
    if index < seed_length {
        index
    } else {
        # is there a less dumb way to do this?
        # well it turned out to be fast, ship it
        var $mirror_count = 1 # == mirror's one-based index == mirror's length
        var $length_with_mirrors = seed_length + $mirror_count
        
        # find which mirror this address is visible through
        while $length_with_mirrors <= index {
            $mirror_count = $mirror_count + 1
            $length_with_mirrors = $length_with_mirrors + $mirror_count
        }
        
        # this last mirror included the index
        # dbg ($length_with_mirrors, $mirror_count, index)
        reflection_start = $mirror_count |> as_zero_based
        reflection_offset = $length_with_mirrors - 1 - index

        index_in_seed(seed_length, reflection_start + reflection_offset)
    }
}

reflection_segment : List(U8), U64, U64 -> Try(List(U8), [OutOfBounds])
reflection_segment = |seed, password_start, password_length| {
    start = password_start |> as_zero_based
    end = start + password_length
    
    seed_length = seed.len()
    
    (start ..< end).iter()
        .map(|index| index_in_seed(seed_length, index))
        |> List.from_iter
        .map_try(|index| seed.get(index))
}

main! = |_args| {
    (seed, password_start, password_length) = parse(input)?    
    
    segment = reflection_segment(seed, password_start, password_length)?
        |> Str.from_utf8()?
    echo!("${segment}\n")
    
    far_segment = reflection_segment(seed, 100_000_000_000_000 + password_start, password_length)?
        |> Str.from_utf8()?
    echo!("${far_segment}\n")
    
	Ok({})
}
