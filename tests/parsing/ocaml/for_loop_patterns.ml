let both start stop =
  for (i) = start () to stop () do emit i done;
  for _ = stop () downto start () do tick () done
