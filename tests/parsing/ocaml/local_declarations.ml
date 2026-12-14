let value =
  let module M = struct let ready = prepare 7 end in
  let exception E of int in
  let open M in
  raise (E ready)

let opened = let open struct let item = prepare 3 end in item

(* Local structure items and value specifications supported by the grammar. *)
let annotated = let type t = int in let external id : t -> t = "id" in id 0
module Declarations = struct
  val provide : int -> int
  let use () = provide 0
end
