type synonym = M.t
type variant = M.variant = private A of int | B
type record = M.record = { mutable value : int }
type extension = M.extension = ..
type extensible = ..
type package = (module Scope : S with type value = int)
module type Refined = S with type value := int
