/// Converts a list of length 2 to a tuple of size 2. panics if passed a list of any other length
pub fn from_list2(list: List(a)) -> #(a, a) {
  let assert [a, b] = list
  #(a, b)
}

pub fn apply(pair: #(a, b), fun: fn(a, b) -> c) {
  fun(pair.0, pair.1)
}

pub fn map_both(pair: #(a, a), fun: fn(a) -> b) -> #(b, b) {
  #(fun(pair.0), fun(pair.1))
}
