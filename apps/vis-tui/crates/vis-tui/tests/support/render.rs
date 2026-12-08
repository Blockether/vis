use ratatui::buffer::{Buffer, CellWidth};

pub fn rows(buffer: &Buffer) -> Vec<String> {
    let area = buffer.area;
    assert_eq!(buffer.content.len(), area.area() as usize);
    (area.top()..area.bottom())
        .map(|y| {
            let mut row = String::new();
            let mut x = area.left();
            while x < area.right() {
                let cell = &buffer[(x, y)];
                let width = cell.cell_width().max(1);
                assert!(
                    width <= area.right() - x,
                    "Text crosses the right edge at ({x}, {y}): {:?}",
                    cell.symbol()
                );
                row.push_str(cell.symbol());
                x += width;
            }
            row
        })
        .collect()
}

#[track_caller]
pub fn assert_text(buffer: &Buffer, case: &str, expected: &[&str]) {
    let text = rows(buffer).join("\n");
    for word in expected {
        assert!(text.contains(word), "{case}: missing {word:?}\n{text}");
    }
}
