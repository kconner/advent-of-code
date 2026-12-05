my @spots = slurp('9.test.txt').lines>>.split(',')>>.Int;

# problem 1

sub area($sa, $sb) {
  (1 + abs($sa[0] - $sb[0])) * (1 + abs($sa[1] - $sb[1]));
}

say @spots.combinations(2).map({area(|$_)}).sort[*-1];

# problem 2

# each rectangle whose area we'd accept has an edge rectangle and potentially
# an inner rectangle. if that inner rectangle has nonzero area, there must be
# no red spots within or i'll reject it.
# in theory you could still satisfy the red plus green rule in that case,
# but let's first assume you can't.

# ok that doesn't work, and i think the reason is that you don't need to have
# red spots inside to have holes, because you can carve all the way across.
# so it's better to say, is there an edge line running through the interior.

# no, that won't work either, because you can be on the exterior.

# hmmm.

sub spotless($sa, $sb) {
  say $sa, $sb;
  my $inner-x = min($sa[0], $sb[0])^..^max($sa[0], $sb[0]);
  my $inner-y = min($sa[1], $sb[1])^..^max($sa[1], $sb[1]);

  say $inner-x;
  say $inner-y;
  return True if $inner-x.elems * $inner-y.elems eq 0;

  return ! @spots.first({$_[0] ~~ $inner-x and $_[1] ~~ $inner-y})
}

say @spots.combinations(2).map({area(|$_), $_}).sort.reverse.grep({spotless(|$_[1])});
