# SDK HTTP recordings

The shards in `contract/fixtures/sdk-exchanges.json.parts/` contain the
recorded SDK exchanges. `bin/split-fixtures` makes the shards from a
large fixture. The replay tool checks their order, size and SHA-256 before
it reads the 326 exchanges.

Build `vis-golden`, then run `tools/e2e/sdk-recordings.py`. The report uses a
fresh loopback `vis-micro` with no installed runtimes or providers. The
recording groups exchanges by route, not by setup order. Refusals on existing
sessions, views, jobs, files, apps or leases are differences, not proof that
correctly leased requests fail. Use the ordered golden scenarios to check
those paths. Run drain and stop last so the process stays up for the other
exchanges. The old 189-case baseline is in [differences.txt](differences.txt).
