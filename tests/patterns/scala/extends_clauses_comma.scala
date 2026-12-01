// MATCH:
class Good extends First(1) , Second(2)(3)(using 4)

class WrongArgument extends First(1) , Second(2)(9)(using 4)
class WrongParent extends Second(2) , First(1)(3)(using 4)
