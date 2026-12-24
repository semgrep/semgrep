// ERROR: match
export abstract class Child extends Base {
  abstract size: number;
  abstract override readonly name: string;
}

abstract class NoOverride extends Base {
  abstract readonly name: string;
}

abstract class NoReadonly extends Base {
  abstract override name: string;
}

abstract class NoAbstract extends Base {
  override readonly name: string = "a";
}
