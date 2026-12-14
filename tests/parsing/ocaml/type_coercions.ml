let annotation x = (x : Source.t)
let convert x = (x : Source.t :> Target.t)
let coerce x = (x :> Target.t)
let return x : Source.t :> Target.t = x
let value = input ()
let widened : Source.t :> Target.t = value
let label value = accept ~(value : Source.t :> Target.t)
let tuple value = (~(value :> Target.t), 1)
let field value = { value : Source.t :> Target.t }
let assigned value = { value :> Target.t = value }
class widen value = object
  val field : Source.t :> Target.t = value
end
