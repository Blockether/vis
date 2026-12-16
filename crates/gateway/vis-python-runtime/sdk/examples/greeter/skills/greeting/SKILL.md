---
name: greeting
description: Use when the user requests a greeting using the greeter extension.
---

# Greeting procedure

1. Read `references/style.md` beside this skill if you need to check the tone.
2. In Python, call `greet.hello` with the requested name and case. In Babashka, call `greet/hello`
   with the same inputs.
3. Display the returned `text`. Get permission before you send the greeting to another service.

Reading or installing this skill does not authorize tool calls or messages.
