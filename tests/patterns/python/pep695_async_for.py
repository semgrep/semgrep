# PEP 695 generics force the tree-sitter parser (pfff cannot parse them).
# The async keyword on the for loop below must not be dropped.
def f[T](x: T) -> T:
    return x


class E:
    async def stream(self):
        # ERROR: match
        async for step in self.generate(1):
            yield step
