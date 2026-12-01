// MATCH:
class PlainMixin extends First(1) with Second

// MATCH:
class MixinWithArgs extends First(1) with Second(2)

// MATCH:
class MixinWithClauses extends First(1) with Second(2)(3)(using 4)

// MATCH:
class MixinAfterOther extends First(1) with Other with Second(2)

// MATCH:
class CommaParents extends First(1), Second(2)

class MissingMixin extends First(1) with Other
class MissingFirst extends Second(2)
