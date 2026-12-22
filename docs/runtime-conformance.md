# Session conformance

Run this from a Vis checkout against a trusted, staged package. The runner
executes the package directly with your permissions. It does not start a jail.

```sh
uv run --no-project tools/runtime-conformance.py /path/to/package
```

For a system interpreter, put its token on PATH or pass
`--interpreter /path/to/executable`. To keep probes outside the package,
pass `--spec /path/to/vis-tests.json`. Shipped sessions include the file.

The package owns the source strings. Put them under `conformance` in
`vis-tests.json`. The peer runs them in one session, in this order.

| Key | Expected action |
| --- | --- |
| unicode | Print Ż🐈. |
| streams | Print out to stdout, then err to stderr. |
| worker | Print worker from a joined task. |
| echo | Call demo.echo with word equal to ping. Print the reply. |
| source | Check that the generated source for demo.echo names word. Print ok. |
| read | Read a variable before it exists. This must fail. |
| state | Save 42 in the variable without printing. |
| fail | Raise an evaluation error. |
| read | Print the saved variable after the error. |
| display | Return 42 with display text 42, or print 42. |
| interrupt | Print ready, flush, then wait for a user interrupt. |

Every print ends with a newline. The host checks stream order, frame sizes,
sequence numbers, status, tool arguments, the codec and negotiated limits.
It sends shutdown after the interrupt. The deadline covers the whole run.

For distribution CI, add a top-level `home` probe that prints the contents
of `~/probe.txt`. A package that needs a downloaded interpreter can supply
`archives` keyed by platform with `url`, `sha256` and `member`. CI also tests
home expansion through the gateway. A local adapter needs no registry entry
or edits to the runner.
