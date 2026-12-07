from blockether import vis

ext = vis.Extension()


def public_helper(name):
    return f"Hello, {name}"


@ext.tool
def echo(value):
    return value


class Hello:
    def greet(self, name, punctuation="!"):
        return public_helper(name) + punctuation


ext.expose(Hello(), name="hello")
