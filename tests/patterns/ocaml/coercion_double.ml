(* ERROR: match *)
let record_field value = { field : Source.t :> Target.t = convert value }
(* ERROR: match *)
let expr_coercion value = (convert value : Source.t :> Target.t)
let wrong_target value = (convert value : Source.t :> Other.t)
let wrong_source value = (convert value : Other.t :> Target.t)
