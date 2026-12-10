import shlex

from blockether.vis import Extension
from blockether.vis.aio import Shell as Process


class Shell:
    async def run(self, directory):
        target = shlex.quote(f"{directory}/written.txt")
        result = await Process(
            f"printf granted > {target} && cat {target}",
            is_jailed=True,
            allow_read_write=[directory],
        )
        try:
            await Process("true", is_jailed=True, allow_read_write=["/etc"])
            refused = "The outside path was not refused."
        except Exception as error:
            refused = f"{type(error).__name__}: {error}"
        return {"text": str(dict(result)), "refused": refused}


ext = Extension()
ext.expose(Shell(), name="shell")
