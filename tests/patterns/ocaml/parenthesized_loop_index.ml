(* ERROR: match *)
let positive start stop = for (i) = start () to stop () do emit i done
let descending start stop = for (i) = stop () downto start () do emit i done
let different_argument start stop = for (i) = start () to stop () do emit 0 done
