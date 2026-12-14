let marked_unit = begin%example.empty end
let unit_and_value = M.(), M.(value)
let sequence = M.(first (); second ())
let containers = M.[value], M.[|value|], M.{ value }
let M.(bound) = input
let M.(A bound, ()) = pair
let read = function M.(A value, ()) -> value | M.([], ()) -> 0
let read_unit = function M.() -> 1
