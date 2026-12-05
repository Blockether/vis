from blockether.vis import Extension

ext = Extension("vis-greeter", description="Small greeting tools for Vis.", alias="greeter")


@ext.tool
def greet(name: str) -> str:
    """Return a greeting for a name."""
    return f"Hello, {name}!"
