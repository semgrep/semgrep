let inspect (tuple : int * name:string * bool) =
  match tuple with
  (* ERROR: match *)
  | _, ~name, .. -> consume name
  | exception Exit -> skip ""
