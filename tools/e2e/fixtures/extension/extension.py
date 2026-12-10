from blockether import vis

ext = vis.Extension()


def public_helper(name):
    return f"Hello, {name}"


@ext.tool
async def echo(value):
    return value


class Hello:
    async def greet(self, name, punctuation="!"):
        return public_helper(name) + punctuation


ext.expose(Hello(), name="hello")
