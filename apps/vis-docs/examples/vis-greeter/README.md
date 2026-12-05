# Greeting tools

This example declares one greeting tool in `vis-extension.json`.

To install the Python example from the Vis repository root, use:

```sh
vis-agent extension install . --subdirectory apps/vis-docs/examples/vis-greeter --project --trust
```

To list a public copy, submit its GitHub repository URL and set **Project folder** to
the directory with `vis-extension.json`. If you move this
example to a repository root, leave the folder empty. The catalog links to GitHub;
no separate package upload is needed.

After installation, start Vis or use `/reload`. Ask the agent to call
`greeter.greet("Ada")`. The result is `Hello, Ada!`.
