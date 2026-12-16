import asyncio
from dataclasses import dataclass


@dataclass(frozen=True)
class Greeting:
    text: str
    length: int


class Greetings:
    async def greet(self, name, *, suffix=(), prefix="Hello"):
        await asyncio.sleep(0)
        if name == "bad-result":
            return {"text": "Missing length"}
        # Distinguish an omitted default from an explicit empty JSON array.
        ending = "!" if isinstance(suffix, tuple) else "".join(suffix)
        text = f"{prefix}, {name}{ending}" if prefix is not None else f"{name}{ending}"
        return Greeting(text, len(text))
