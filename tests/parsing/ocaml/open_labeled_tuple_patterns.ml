let unpack (tuple : int * item:string * bool) =
  let (first, ~item:label, ..) = tuple in
  (first, label)

let pick (tuple : int * item:string * bool) =
  match tuple with
  | _, ~item, .. -> item
  | exception Exit -> ""
