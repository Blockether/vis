from blockether.vis import Extension

ext = Extension()


@ext.tool
def greet(name: str) -> str:
    return f"Hello, {name}!"
