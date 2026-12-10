import shlex

from blockether.vis import Bash, Extension


class Shell:
    async def run(self, directory):
        target = shlex.quote(f"{directory}/written.txt")
        result = Bash(
            f"printf granted > {target} && cat {target}",
            is_jailed=True,
            allow_read_write=[directory],
        ).wait(60)
        try:
            Bash("true", is_jailed=True, allow_read_write=["/etc"]).wait(60)
            refused = "The outside path was not refused."
        except Exception as error:
            refused = f"{type(error).__name__}: {error}"
        return {"text": str(dict(result)), "refused": refused}


ext = Extension()
ext.expose(Shell(), name="shell")
