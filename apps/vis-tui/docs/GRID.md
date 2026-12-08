# Render tests and terminal captures

Use input fixtures from `fixtures/`. Paint with the production renderer at
the required terminal sizes and themes. Check that the text fits in the frame.
Check the labels and controls that the user needs. Check their columns when
the layout specifies them.

Keep few inline text snapshots. Compare plain rows with `assert_eq!` for
the footer and the transcript theme examples. Give a reason in the commit
when you change a snapshot to make a test pass.

The replay tests send keys and wait for text in a pseudo terminal. They check
the exit status and use the frame log to find repeated updates. See
[End-to-end terminal checks](TUIDIFF.md).

## Capture format

The capture tools can write `vis-tui-grid/1` JSON for visual review. The file
records the width, height, theme, source, and rows of styled text. Each run
stores its text and a style index. A PTY capture also records the cursor
position and visibility.

Use the capture example to render a PNG from the JSON. See
[Capture the terminal client](CAPTURE.md).
