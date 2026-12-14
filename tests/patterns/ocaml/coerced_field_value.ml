(* ERROR: match *)
let positive value = { field : Source.t :> Target.t = convert value }
let different_type value = { field : Source.t :> Other.t = convert value }
let different_operand value = { field : Source.t :> Target.t = passthrough value }
