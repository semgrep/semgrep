abstract class Base {
  abstract readonly name: string;
  protected abstract size: number;
  abstract describe(): string;
}

export abstract class Child extends Base {
  abstract override readonly name: string;
  protected abstract override size: number;
  abstract override describe(): string;
  abstract override: boolean;
}
