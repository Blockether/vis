# Factory workflows

Edit workflow source only in this directory. The file `review.py` defines the
workflow `review`. The name of its one `@workflow` function can differ.

Before you end a turn, check each file that you changed:

```python
source = (project_root_path / "review.py").read_text()
print((await factory.check("review", source))["workflow"])
```

The factory reads the title, inputs, activities, and triggers from the source
without running it. The check also loads the file as a run would, so it can
report errors in imports or other code at the top level. It does not start a run
or save a version.

The factory reads changes when no turn is active in this project. A change that
loads becomes a new version. If the file does not load, runs continue with the
last version. Use the Workflows page to remove a workflow or restore a version.
Deleting its file does not remove a workflow.
