# Vis font arena

Run a private comparison of 100 font pairs, then invite a group to rank the last 20.
This tool has its own database. It does not read the Vis store or change Companion settings.

Use Node 24 or later, Python 3 and curl. Put cloudflared on PATH for group voting.
Run from this directory.

```sh
python3 install.py
node --test *.test.mjs
node server.mjs
```

Open http://127.0.0.1:47831 on the host. Set PORT to choose another local port.
The server stores fonts and votes.sqlite in ~/.local/share/vis-font-arena.
Set ARENA_HOME to a fresh directory before installation and startup for a new poll.
Keep pairs.txt fixed for the duration of a poll. A catalog change before
the first vote redraws the matches. Active polls reject catalog changes.

To vote on a phone on the same trusted Wi-Fi, set ARENA_LAN to the computer's
private IPv4 address before startup. Open http://ADDRESS:PORT/KEY/ with the
value of ARENA_HOME/phone-key. This private link controls the owner's votes
and undo, but cannot start sharing or close group voting. Do not send it to
participants. This LAN connection uses HTTP. Unset ARENA_LAN to disable it.

Ballots, preview styles and results use anonymous identifiers. Use the local
database to recover the winning names after closing. The font files keep
their original metadata and link to aggregated OFL notices. The comparison
is blind in normal use, not a way to conceal files from inspection.

The default example is adapted from the Vis RunCases gallery. To use a reviewed
excerpt, place a sample.json with the same fields in ARENA_HOME. All its fields
are shared with guests. Never put secrets or private session records in it.

The first 50 votes compare all pairs once. Another 25 halve the field again.
Fifteen winners drawn in advance get a bye. Five more votes reduce the other
ten to five. Undo is available until the organizer starts the group round.

The share button opens a temporary Cloudflare Quick Tunnel to a separate guest
server. Keep the process and computer running. Share the whole link only with
invited voters. Anyone with the link can join under an unused name. Names are
labels, not verified accounts. A browser cookie resumes the ballot at the same
tunnel address. A new tunnel changes the address. Completed votes stay in SQLite.

Each voter sees five rounds of ten comparisons in random order. Every finalist
faces the same five opponents for each voter. Only complete ballots count.
Close voting after at least two people finish. Ties use the sum of defeated
opponents' wins, then catalog order. The results link shows the top five.
Stop sharing to shut down the guest server. The local organizer view stays open.

Each row of pairs.txt names a text family and two code partners. fonts.json pins
the Fontsource version, the SHA-256 of the concatenated files in installer order,
and their count. See docs/deps/font-arena.md for bundled sizes and license details.
