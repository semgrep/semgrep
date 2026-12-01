class BaseArguments extends Parent(1) (using 2)
class MultipleParents extends First(1), Second(2)(3)(using 4)
class WithParents extends First(1) with Second(2)(3)(using 4)
class PlainMixin extends First(1) with Second
