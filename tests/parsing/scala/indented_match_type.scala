type Element[X] = X match
  case String => Char
  case Array[t] => t
