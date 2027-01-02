//! The rendered half of the side-by-side view reflows a paragraph to its
//! own width, not to the source pane's.
//!
//! The reflow read its width from the pane in focus, which in the
//! side-by-side view is the source. The source pane is a little wider than
//! the rendered one, so a line reflowed to it overflowed the rendered pane
//! by a word's trailing space, and that space wrapped onto a blank row of
//! its own: blank gaps inside paragraphs, which read as paragraph breaks
//! (in the usability study, in a hard-wrapped handbook).

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use fresh::config::Config;

const WIDTH: u16 = 150;
const HEIGHT: u16 = 40;

const DOC: &str = "\
## Who we serve

Most of our learners are adults between twenty-five and sixty who left
school early, arrived recently from another country, or simply never had
the chance to practise. Some want to read to their children; others want
a better job, a driving licence, or to fill in a form without help.
Their reasons are their own and we never ask them to justify them.

## Your First Week

Your first week is about getting to know your learner, not about
teaching. Meet in a public place, introduce yourself, and ask what they
would like to read. Bring two or three short texts of different
difficulty and let them choose. Write a short note after the session in
the shared log so the coordinator can follow along.
";

/// The rendered pane's rows: right of the divider, the column holding `│`
/// on every row.
///
/// `rendered_rows` trims both ends. The rendered half is narrower than the
/// page measure, so it keeps its indicator gutter rather than reclaim one
/// (issue #2146) and every row carries that left margin; the reflow
/// assertions are about where a line breaks, not about what precedes it.
/// `untrimmed_rendered_rows` keeps the margin, for the one assertion that is
/// about it.
fn untrimmed_rendered_rows(h: &EditorTestHarness) -> Vec<String> {
    rendered_rows_inner(h, false)
}

fn rendered_rows(h: &EditorTestHarness) -> Vec<String> {
    rendered_rows_inner(h, true)
}

fn rendered_rows_inner(h: &EditorTestHarness, trim_start: bool) -> Vec<String> {
    let rows: Vec<Vec<char>> = (1..HEIGHT - 1)
        .map(|r| {
            let mut row: Vec<char> = h.screen_row_text(r).chars().collect();
            row.resize(WIDTH as usize, ' ');
            row
        })
        .collect();
    let divider = (WIDTH as usize / 3..WIDTH as usize * 2 / 3)
        .find(|&c| {
            rows.iter()
                .skip(1)
                .all(|r| r[c] == '│' || r[c] == '█' || r[c] == '▐')
        })
        .unwrap_or(WIDTH as usize / 2);
    rows.iter()
        .map(|r| {
            let row: String = r[divider + 1..].iter().collect();
            let row = row.trim_end();
            if trim_start {
                row.trim_start().to_string()
            } else {
                row.to_string()
            }
        })
        .collect()
}

#[test]
fn the_rendered_pane_reflows_a_paragraph_to_its_own_width() {
    let temp = tempfile::TempDir::new().unwrap();
    let root = temp.path().join("project");
    let plugins = root.join("plugins");
    std::fs::create_dir_all(&plugins).unwrap();
    copy_plugin(&plugins, "markdown_compose");
    copy_plugin_lib(&plugins);
    let md = root.join("handbook.md");
    std::fs::write(&md, DOC).unwrap();
    let mut config = Config::default();
    config.editor.line_wrap = true;
    let mut h =
        EditorTestHarness::with_config_and_working_dir(WIDTH, HEIGHT, config, root).unwrap();
    h.open_file(&md).unwrap();
    h.wait_for_screen_contains("Who we serve").unwrap();
    h.run_palette_command("Markdown: Source and Rendered Side by Side")
        .unwrap();
    h.wait_for_prompt_closed().unwrap();
    // Settled: the source pane has the focus, and the paragraph has been
    // reflowed for the rendered pane.
    h.wait_until_stable(|h| {
        let rows = rendered_rows(h);
        rows.iter().any(|r| r == "Your First Week") && rows.iter().any(|r| r.ends_with("them."))
    })
    .unwrap();
    // The rendered half is narrower than the page measure, so it has no desk
    // margin to take the gutter from and keeps it at the text's expense
    // (issue #2146). Before that, this half showed no diagnostic, git or
    // fold marker at all. `rendered_rows` trims, so measure the margin on
    // the untrimmed rows.
    let margin = untrimmed_rendered_rows(&h)
        .into_iter()
        .filter(|r| !r.trim().is_empty())
        .filter_map(|r| r.chars().position(|c| !c.is_whitespace()))
        .min()
        .expect("the rendered pane draws something");
    assert!(
        margin > 0,
        "the rendered half must keep its indicator gutter rather than render \
         flush against the divider; text started at column {margin}"
    );

    let rows = rendered_rows(&h);
    let first = rows
        .iter()
        .position(|r| r.starts_with("Most of our"))
        .unwrap();
    let last = rows.iter().position(|r| r.ends_with("them.")).unwrap();
    assert!(
        rows[first..=last].iter().all(|r| !r.is_empty()),
        "no blank row inside the paragraph:\n{}",
        rows[first..=last].join("\n")
    );
}
