---
name: vis-docs
description: Edit the Vis manual or README for people who use Vis or build on it.
---

Start with the reader's goal. Show the shortest path to a useful result before you describe how Vis works.
Show the chat or UI steps first when they solve the task.
State prerequisites, costs, permissions, and destructive effects before the action.
Use exact names and concrete values. Keep guides separate from reference.
Give each fact one owner and link to it. Do not copy the manual into the README.
Run the docs checks in `.github/workflows/docs.yml`. For OpenAPI changes, also run
`com.blockether.vis.contract.openapi-test`.
