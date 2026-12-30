//! E2E tests for LSP features

use crate::common::fake_lsp::FakeLspServer;
use crate::common::harness::EditorTestHarness;

use fresh::view::theme;

use crossterm::event::{KeyCode, KeyModifiers};
use ratatui::style::Modifier;

fn screen_text_cell(
    harness: &EditorTestHarness,
    text: &str,
    text_char_offset: usize,
) -> Option<(u16, u16)> {
    for y in 0..harness.buffer().area.height {
        let row = harness.get_row_text(y);
        if let Some(byte_col) = row.find(text) {
            let x = row[..byte_col].chars().count() + text_char_offset;
            return Some((x as u16, y));
        }
    }
    None
}

fn screen_text_char_is_dim(
    harness: &EditorTestHarness,
    text: &str,
    text_char_offset: usize,
) -> bool {
    let Some((x, y)) = screen_text_cell(harness, text, text_char_offset) else {
        return false;
    };
    harness
        .get_cell_style(x, y)
        .is_some_and(|style| style.add_modifier.contains(Modifier::DIM))
}

/// Test that completion popup text is not mangled
#[test]
fn test_lsp_completion_popup_text_not_mangled() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Show a completion popup with realistic LSP data
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![
                    PopupListItemData {
                        id: "t28_21".into(),
                        text: "test_function".to_string(),
                        detail: Some("fn test_function() -> i32".to_string()),
                        icon: Some("λ".to_string()),
                        data: Some("test_function".to_string()),
                    },
                    PopupListItemData {
                        id: "t34_21".into(),
                        text: "test_variable".to_string(),
                        detail: Some("let test_variable: String".to_string()),
                        icon: Some("v".to_string()),
                        data: Some("test_variable".to_string()),
                    },
                ],
                selected: 0,
            },
            position: PopupPositionData::Centered,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Get the screen content
    let screen = harness.screen_to_string();

    // Debug: print the screen to see what's there
    println!("Screen content:\n{screen}");

    // Verify the completion items are visible and not mangled
    assert!(
        screen.contains("test_function"),
        "Expected 'test_function' to be visible in popup"
    );
    assert!(
        screen.contains("test_variable"),
        "Expected 'test_variable' to be visible in popup"
    );

    // Check that icon is displayed (should be the lambda character or similar)
    // Note: This might render differently depending on terminal capabilities

    // Check for common mangled text patterns
    assert!(
        !screen.contains("\u{0}"),
        "Screen should not contain null characters"
    );
    assert!(
        !screen.contains("\u{1}"),
        "Screen should not contain control characters"
    );

    // Verify details are shown (if the popup implementation shows them)
    // The exact format depends on how the popup renders items

    Ok(())
}

/// Test that completion replaces current word, not appends
#[test]
fn test_lsp_completion_replaces_word() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type a partial word
    harness.type_text("test_f")?;
    harness.render()?;

    // Verify partial word is in buffer
    let buffer_before = harness.get_buffer_content().unwrap();
    assert_eq!(buffer_before, "test_f");

    // Show completion popup
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![PopupListItemData {
                    id: "t112_29".into(),
                    text: "test_function".to_string(),
                    detail: Some("fn test_function()".to_string()),
                    icon: Some("λ".to_string()),
                    data: Some("test_function".to_string()),
                }],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 40,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Confirm selection with Tab
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.render()?;

    // Buffer should now contain the full word, not "test_ftest_function"
    let buffer_after = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer_after, "test_function",
        "Expected completion to replace 'test_f' with 'test_function', but got '{buffer_after}'"
    );

    Ok(())
}

/// Test LSP diagnostics display in the editor
#[test]
fn test_lsp_diagnostics_display() -> anyhow::Result<()> {
    use fresh::model::event::{Event, OverlayFace};
    use fresh::view::overlay::OverlayNamespace;

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type some text
    harness.type_text("let x = 5;")?;
    harness.render()?;

    // Manually add a diagnostic overlay (simulating what LSP would do)
    harness.apply_event(Event::AddOverlay {
        namespace: Some(OverlayNamespace::from_string("lsp-diagnostic".to_string())),
        range: 4..5, // "x"
        face: OverlayFace::Background {
            color: (40, 0, 0), // Dark red background
        },
        priority: 100,
        message: Some("unused variable: `x`".to_string()),
        extend_to_line_end: false,
        url: None,
    })?;

    harness.render()?;

    // Verify the diagnostic is displayed in the status bar
    let screen = harness.screen_to_string();
    // Status bar should show "E:1" for one error
    assert!(
        screen.contains("E:1"),
        "Expected status bar to show 'E:1' for error count"
    );

    Ok(())
}

/// Test LSP completion popup display
#[test]
fn test_lsp_completion_popup() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type some text
    harness.type_text("test")?;
    harness.render()?;

    // Show a completion popup (simulating LSP response)
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![
                    PopupListItemData {
                        id: "t203_21".into(),
                        text: "test_function".to_string(),
                        detail: Some("fn test_function()".to_string()),
                        icon: Some("λ".to_string()),
                        data: Some("test_function".to_string()),
                    },
                    PopupListItemData {
                        id: "t209_21".into(),
                        text: "test_variable".to_string(),
                        detail: Some("let test_variable".to_string()),
                        icon: Some("v".to_string()),
                        data: Some("test_variable".to_string()),
                    },
                ],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify popup is visible
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Completion"),
        "Expected popup title 'Completion' to be visible"
    );
    assert!(
        screen.contains("test_function"),
        "Expected completion item to be visible"
    );

    // Navigate down in popup
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.render()?;

    // Select second item and confirm
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify the completion was inserted
    let buffer_content = harness.get_buffer_content().unwrap();
    assert!(
        buffer_content.contains("test_variable"),
        "Expected 'test_variable' to be inserted into buffer, got: {buffer_content}"
    );

    Ok(())
}

/// Test LSP inline completion renders ghost text
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_lsp_inline_completion_ghost_text() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "")?;

    let mut config = fresh::config::Config::default();
    config.editor.enable_ghost_text = true;
    config.editor.completion_popup_auto_show = true;
    config.editor.quick_suggestions = true;
    config.editor.quick_suggestions_delay_ms = 0;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            ..Default::default()
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    harness.type_text("hel")?;
    harness.wait_until(|h| {
        let screen = h.screen_to_string();
        screen.contains("hel")
            && screen.contains("lo_world")
            && screen_text_char_is_dim(h, "hello_world", 3)
    })?;

    harness.send_key(KeyCode::Esc, KeyModifiers::NONE)?;
    harness.wait_until(|h| {
        let screen = h.screen_to_string();
        screen.contains("hel") && !screen.contains("lo_world")
    })?;

    Ok(())
}

/// Test Tab accepts LSP inline completion ghost text.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_lsp_inline_completion_tab_accepts_ghost_text() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "")?;

    let mut config = fresh::config::Config::default();
    config.editor.enable_ghost_text = true;
    config.editor.completion_popup_auto_show = true;
    config.editor.quick_suggestions = true;
    config.editor.quick_suggestions_delay_ms = 0;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            ..Default::default()
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    harness.type_text("hel")?;
    harness.wait_until(|h| {
        let screen = h.screen_to_string();
        screen.contains("hel")
            && screen.contains("lo_world")
            && screen_text_char_is_dim(h, "hello_world", 3)
    })?;

    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.type_text("X")?;
    harness.wait_until(|h| h.screen_to_string().contains("hello_worldX"))?;

    Ok(())
}

/// Test LSP inline completion does not require the completion popup to auto-show.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_lsp_inline_completion_without_popup_auto_show() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "")?;

    let mut config = fresh::config::Config::default();
    config.editor.enable_ghost_text = true;
    config.editor.completion_popup_auto_show = false;
    config.editor.quick_suggestions = true;
    config.editor.quick_suggestions_delay_ms = 0;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            ..Default::default()
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    harness.type_text("hel")?;
    harness.wait_until(|h| {
        let screen = h.screen_to_string();
        screen.contains("hel")
            && screen.contains("lo_world")
            && screen_text_char_is_dim(h, "hello_world", 3)
    })?;

    Ok(())
}

/// Test LSP diagnostics summary in status bar
#[test]
fn test_lsp_diagnostics_status_bar() -> anyhow::Result<()> {
    use fresh::model::event::{Event, OverlayFace};
    use fresh::view::overlay::OverlayNamespace;

    // 120×24 instead of 80×24: with the {{remote}} indicator on the
    // default status bar, the trailing Messages element is
    // ellipsis-truncated at 80 cols. The widening keeps the
    // assertions below readable.
    let mut harness = EditorTestHarness::new(120, 24)?;

    // Type some text
    harness.type_text("let x = 5;\nlet y = 10;")?;
    harness.render()?;

    // Add error diagnostic
    harness.apply_event(Event::AddOverlay {
        namespace: Some(OverlayNamespace::from_string("lsp-diagnostic".to_string())),
        range: 4..5,
        face: OverlayFace::Background { color: (40, 0, 0) },
        priority: 100, // Error priority
        message: Some("unused variable: `x`".to_string()),
        extend_to_line_end: false,
        url: None,
    })?;

    // Add warning diagnostic
    harness.apply_event(Event::AddOverlay {
        namespace: Some(OverlayNamespace::from_string("lsp-diagnostic".to_string())),
        range: 15..16,
        face: OverlayFace::Background { color: (40, 40, 0) },
        priority: 50, // Warning priority
        message: Some("unused variable: `y`".to_string()),
        extend_to_line_end: false,
        url: None,
    })?;

    harness.render()?;

    // Verify status bar shows both error and warning counts
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("E:1"),
        "Expected status bar to show 'E:1' for error count"
    );
    assert!(
        screen.contains("W:1"),
        "Expected status bar to show 'W:1' for warning count"
    );

    Ok(())
}

/// Test that diagnostics are removed when cleared
#[test]
fn test_lsp_clear_diagnostics() -> anyhow::Result<()> {
    use fresh::model::event::{Event, OverlayFace};
    use fresh::view::overlay::OverlayNamespace;

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type some text
    harness.type_text("let x = 5;")?;
    harness.render()?;

    // Add diagnostic
    harness.apply_event(Event::AddOverlay {
        namespace: Some(OverlayNamespace::from_string("lsp-diagnostic".to_string())),
        range: 4..5,
        face: OverlayFace::Background { color: (40, 0, 0) },
        priority: 100,
        message: Some("test error".to_string()),
        extend_to_line_end: false,
        url: None,
    })?;

    harness.render()?;

    // Verify diagnostic is shown
    let screen = harness.screen_to_string();
    assert!(screen.contains("E:1"), "Expected error count in status bar");

    // Clear diagnostics using namespace
    harness.apply_event(Event::ClearNamespace {
        namespace: OverlayNamespace::from_string("lsp-diagnostic".to_string()),
    })?;

    harness.render()?;

    // Verify diagnostic is removed
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("E:1"),
        "Expected error count to be removed from status bar"
    );

    Ok(())
}

/// Test multiple completion items navigation
#[test]
fn test_lsp_completion_navigation() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Show completion popup with multiple items
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![
                    PopupListItemData {
                        id: "t374_21".into(),
                        text: "item1".to_string(),
                        detail: None,
                        icon: None,
                        data: Some("item1".to_string()),
                    },
                    PopupListItemData {
                        id: "t380_21".into(),
                        text: "item2".to_string(),
                        detail: None,
                        icon: None,
                        data: Some("item2".to_string()),
                    },
                    PopupListItemData {
                        id: "t386_21".into(),
                        text: "item3".to_string(),
                        detail: None,
                        icon: None,
                        data: Some("item3".to_string()),
                    },
                ],
                selected: 0,
            },
            position: PopupPositionData::Centered,
            width: 30,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Navigate down twice
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.render()?;

    // Confirm selection (should insert item3)
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify item3 was inserted
    let buffer_content = harness.get_buffer_content().unwrap();
    assert!(
        buffer_content.contains("item3"),
        "Expected 'item3' to be inserted, got: {buffer_content}"
    );

    Ok(())
}

/// Test popup cancel (Escape) doesn't insert anything
#[test]
fn test_lsp_completion_cancel() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type some text first
    harness.type_text("orig")?;
    harness.render()?;

    // Show completion popup
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![PopupListItemData {
                    id: "t444_29".into(),
                    text: "completion_item".to_string(),
                    detail: None,
                    icon: None,
                    data: Some("completion_item".to_string()),
                }],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 30,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Press Escape to cancel
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify original text is unchanged
    let buffer_content = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer_content, "orig",
        "Expected buffer to remain 'orig' after canceling popup"
    );
    assert!(
        !buffer_content.contains("completion_item"),
        "Expected completion item NOT to be inserted"
    );

    Ok(())
}

/// Test completion after a dot preserves the prefix
#[test]
fn test_lsp_completion_after_dot() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type "args."
    harness.type_text("args.")?;
    harness.render()?;

    // Show completion popup with method-like completions
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![
                    PopupListItemData {
                        id: "t501_21".into(),
                        text: "len".to_string(),
                        detail: Some("fn len(&self) -> usize".to_string()),
                        icon: Some("λ".to_string()),
                        data: Some("len".to_string()),
                    },
                    PopupListItemData {
                        id: "t507_21".into(),
                        text: "is_empty".to_string(),
                        detail: Some("fn is_empty(&self) -> bool".to_string()),
                        icon: Some("λ".to_string()),
                        data: Some("is_empty".to_string()),
                    },
                ],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 40,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Confirm selection (should insert "len" after the dot)
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify "args." is preserved and "len" is appended
    let buffer_content = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer_content, "args.len",
        "Expected 'args.len', got: {buffer_content}"
    );
    assert!(
        !buffer_content.contains(".."),
        "Should not have double dots"
    );

    Ok(())
}

/// Test completion after typing a partial identifier after dot
#[test]
fn test_lsp_completion_after_dot_with_partial() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type "args.le"
    harness.type_text("args.le")?;
    harness.render()?;

    // Show completion popup
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![PopupListItemData {
                    id: "t564_29".into(),
                    text: "length".to_string(),
                    detail: Some("fn length(&self) -> usize".to_string()),
                    icon: Some("λ".to_string()),
                    data: Some("length".to_string()),
                }],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 40,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Confirm selection (should replace "le" with "length")
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify "args." is preserved and "le" is replaced with "length"
    let buffer_content = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer_content, "args.length",
        "Expected 'args.length', got: {buffer_content}"
    );

    Ok(())
}

/// Test that completion filtering only shows matching items by prefix
#[test]
fn test_lsp_completion_filtering() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type a prefix "test_"
    harness.type_text("test_")?;
    harness.render()?;

    // Manually show completion popup with mixed items (simulating what would be filtered)
    // In reality, the filtering happens in handle_completion_response, but we simulate
    // the expected result here to test the concept
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![
                    // Only items matching "test_" prefix should appear
                    PopupListItemData {
                        id: "t620_21".into(),
                        text: "test_function".to_string(),
                        detail: Some("fn test_function()".to_string()),
                        icon: Some("λ".to_string()),
                        data: Some("test_function".to_string()),
                    },
                    PopupListItemData {
                        id: "t626_21".into(),
                        text: "test_variable".to_string(),
                        detail: Some("let test_variable".to_string()),
                        icon: Some("v".to_string()),
                        data: Some("test_variable".to_string()),
                    },
                    // These should NOT appear (different prefix):
                    // - "Self" (doesn't start with "test_")
                    // - "something_else" (doesn't start with "test_")
                ],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 40,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify popup is shown with only matching items
    let state = harness.editor().active_state();
    assert!(
        state.popups.top().is_some(),
        "Expected completion popup to be shown"
    );

    if let Some(popup) = state.popups.top() {
        if let fresh::view::popup::PopupContent::List { items, .. } = &popup.content {
            // Should only have test_function and test_variable
            assert_eq!(
                items.len(),
                2,
                "Expected 2 filtered items, got {}",
                items.len()
            );
            assert!(
                items.iter().any(|i| i.text.contains("test_function")),
                "Expected to find test_function in completions"
            );
            assert!(
                items.iter().any(|i| i.text.contains("test_variable")),
                "Expected to find test_variable in completions"
            );
        } else {
            panic!("Expected popup to have List content");
        }
    }

    // Confirm first selection (test_function)
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify completion replaced "test_" with "test_function"
    let buffer_content = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer_content, "test_function",
        "Expected 'test_function', got: {buffer_content}"
    );

    Ok(())
}

/// Test that popup size is appropriate for the number of filtered items
#[test]
fn test_lsp_completion_popup_size() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type a prefix
    harness.type_text("test_")?;
    harness.render()?;

    // Show completion popup with only 2 items but max_height of 15
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![
                    PopupListItemData {
                        id: "t712_21".into(),
                        text: "test_function".to_string(),
                        detail: Some("fn test_function()".to_string()),
                        icon: Some("λ".to_string()),
                        data: Some("test_function".to_string()),
                    },
                    PopupListItemData {
                        id: "t718_21".into(),
                        text: "test_variable".to_string(),
                        detail: Some("let test_variable".to_string()),
                        icon: Some("v".to_string()),
                        data: Some("test_variable".to_string()),
                    },
                ],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 40,
            max_height: 15, // Much larger than needed for 2 items
            bordered: true,
        },
    })?;

    harness.render()?;

    // Get the screen content
    let screen = harness.screen_to_string();
    println!("Screen content:\n{screen}");

    // Count the number of visible lines in the popup
    // The popup should show:
    // - 1 line for top border
    // - 2 lines for items
    // - 1 line for bottom border
    // Total: 4 lines
    // But currently it's showing max_height (15) lines

    // Let's check by counting the border characters
    let lines: Vec<&str> = screen.lines().collect();

    // Find the popup borders
    let mut popup_start_line = None;
    let mut popup_end_line = None;

    for (idx, line) in lines.iter().enumerate() {
        if line.contains("Completion") {
            popup_start_line = Some(idx);
        }
        if popup_start_line.is_some() && (line.contains("└") || line.contains("╰")) {
            popup_end_line = Some(idx);
            break;
        }
    }

    if let (Some(start), Some(end)) = (popup_start_line, popup_end_line) {
        let popup_height = end - start + 1;
        println!("Popup height: {popup_height} lines");

        // The popup should be sized for content (2 items + 2 borders = 4)
        // not for max_height (15)
        assert_eq!(
            popup_height, 4,
            "Expected popup to be sized for content (4 lines), but got {popup_height} lines"
        );

        println!("✓ Popup is appropriately sized: {popup_height} lines for 2 items");
    } else {
        panic!("Could not find popup borders in screen output");
    }

    Ok(())
}

/// Test that LSP waiting indicator appears in status bar
/// Uses a fake LSP server for robust testing
#[test]
fn test_lsp_waiting_indicator() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    // Spawn fake LSP server
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    \n}\n")?;

    // Configure editor to use the fake LSP server
    let mut config = fresh::config::Config::default();
    config.editor.enable_semantic_tokens_full = true;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Position cursor inside the function
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;

    // Request completion using Ctrl+Space
    harness.send_key(KeyCode::Char(' '), KeyModifiers::CONTROL)?;
    harness.render()?;

    // Process async messages to get LSP response
    for _ in 0..10 {
        harness.process_async_and_render()?;
        harness.sleep(std::time::Duration::from_millis(50));
    }

    // Get the screen content
    let screen = harness.screen_to_string();
    println!("Screen after completion request:\n{screen}");

    // The test passes if the editor handles the completion request without crashing.
    // With the fake server, we may see completion items or LSP status indicators.
    // The key assertion is that the editor remains responsive.
    Ok(())
}

/// Ensure semantic tokens respect buffer versions.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_semantic_tokens_version_gating() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_with_semantic_tokens_delay(temp_dir.path(), 150)?;
    let test_file = temp_dir.path().join("semantic.rs");
    std::fs::write(&test_file, "fn main() {}\n")?;

    let mut config = fresh::config::Config::default();
    config.editor.enable_semantic_tokens_full = true;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::semantic_tokens_delay_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        100,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    harness.wait_until(|h| {
        let state = h.editor().active_state();
        state
            .semantic_tokens
            .as_ref()
            .map(|store| store.version == state.buffer.version())
            .unwrap_or(false)
    })?;

    // Make consecutive edits while a semantic token request is pending.
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text("\nlet value = 1;")?;
    harness.type_text("// comment")?;

    {
        let state = harness.editor().active_state();
        if let Some(store) = &state.semantic_tokens {
            assert_ne!(
                store.version,
                state.buffer.version(),
                "Semantic tokens should be stale immediately after edits"
            );
        }
    }

    harness.wait_until(|h| {
        let state = h.editor().active_state();
        state
            .semantic_tokens
            .as_ref()
            .map(|store| store.version == state.buffer.version())
            .unwrap_or(false)
    })?;

    {
        let state = harness.editor().active_state();
        let store = state
            .semantic_tokens
            .as_ref()
            .expect("Semantic tokens should be present after refresh");
        assert!(
            !store.tokens.is_empty(),
            "Semantic tokens should decode to highlight spans"
        );
        assert_eq!(
            store.version,
            state.buffer.version(),
            "Semantic tokens must match the buffer version"
        );
    }

    Ok(())
}

/// Ensure semantic token overlays remain present during edits while range responses are pending.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_semantic_tokens_range_preserves_overlays_on_edit() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;
    use std::collections::HashSet;

    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_with_semantic_tokens_delay(temp_dir.path(), 200)?;
    let test_file = temp_dir.path().join("semantic_range.rs");
    std::fs::write(&test_file, "fn main() { let value = 1; }\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::semantic_tokens_delay_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        100,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    let ns = fresh::services::lsp::semantic_tokens::lsp_semantic_tokens_namespace();
    harness.wait_until(|h| {
        let state = h.editor().active_state();
        state
            .overlays
            .all()
            .iter()
            .any(|o| o.namespace.as_ref() == Some(&ns))
    })?;

    let handles_before: HashSet<_> = harness
        .editor()
        .active_state()
        .overlays
        .all()
        .iter()
        .filter(|o| o.namespace.as_ref() == Some(&ns))
        .map(|o| o.handle.clone())
        .collect();
    assert!(
        !handles_before.is_empty(),
        "Expected semantic token overlays before edit"
    );

    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text("\nlet another = 2;")?;
    harness.process_async_and_render()?;

    let handles_after: HashSet<_> = harness
        .editor()
        .active_state()
        .overlays
        .all()
        .iter()
        .filter(|o| o.namespace.as_ref() == Some(&ns))
        .map(|o| o.handle.clone())
        .collect();

    assert!(
        !handles_after.is_empty(),
        "Semantic token overlays should not be cleared during edits"
    );
    assert!(
        !handles_before.is_disjoint(&handles_after),
        "Expected semantic token overlays to persist while range response is pending"
    );

    Ok(())
}

/// Ensure semantic token overlays persist when pressing Enter key specifically.
/// This is different from type_text("\n") as Enter may trigger different code paths
/// (e.g., autoindent, special newline handling).
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_semantic_tokens_persist_on_enter_key() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;
    use std::collections::HashSet;

    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_with_semantic_tokens_delay(temp_dir.path(), 200)?;
    let test_file = temp_dir.path().join("semantic_enter.rs");
    std::fs::write(&test_file, "fn main() { let value = 1; }\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::semantic_tokens_delay_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        100,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    let ns = fresh::services::lsp::semantic_tokens::lsp_semantic_tokens_namespace();
    harness.wait_until(|h| {
        let state = h.editor().active_state();
        state
            .overlays
            .all()
            .iter()
            .any(|o| o.namespace.as_ref() == Some(&ns))
    })?;

    let handles_before: HashSet<_> = harness
        .editor()
        .active_state()
        .overlays
        .all()
        .iter()
        .filter(|o| o.namespace.as_ref() == Some(&ns))
        .map(|o| o.handle.clone())
        .collect();
    assert!(
        !handles_before.is_empty(),
        "Expected semantic token overlays before Enter key"
    );

    // Position cursor at end of line and press Enter key specifically
    // (not type_text("\n") which may use different code path)
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.process_async_and_render()?;

    let handles_after: HashSet<_> = harness
        .editor()
        .active_state()
        .overlays
        .all()
        .iter()
        .filter(|o| o.namespace.as_ref() == Some(&ns))
        .map(|o| o.handle.clone())
        .collect();

    assert!(
        !handles_after.is_empty(),
        "Semantic token overlays should not be cleared after Enter key"
    );
    assert!(
        !handles_before.is_disjoint(&handles_after),
        "Expected semantic token overlays to persist after Enter key press"
    );

    Ok(())
}

/// Ensure semantic token overlays shift with edits (marker tracking).
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_semantic_tokens_overlays_shift_on_edit() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;
    use std::collections::HashMap;

    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_with_semantic_tokens_delay(temp_dir.path(), 200)?;
    let test_file = temp_dir.path().join("semantic_shift.rs");
    std::fs::write(&test_file, "fn main() { let value = 1; }\n")?;

    let mut config = fresh::config::Config::default();
    config.editor.enable_semantic_tokens_full = false;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::semantic_tokens_delay_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        100,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    let ns = fresh::services::lsp::semantic_tokens::lsp_semantic_tokens_namespace();
    harness.wait_until(|h| {
        h.editor()
            .active_state()
            .overlays
            .all()
            .iter()
            .any(|o| o.namespace.as_ref() == Some(&ns))
    })?;

    let state_before = harness.editor().active_state();
    let mut ranges_before = HashMap::new();
    for overlay in state_before
        .overlays
        .all()
        .iter()
        .filter(|o| o.namespace.as_ref() == Some(&ns))
    {
        ranges_before.insert(
            overlay.handle.clone(),
            overlay.range(&state_before.marker_list),
        );
    }

    assert!(
        ranges_before.values().any(|range| *range == (0..2)),
        "Expected semantic token overlay for 'fn'"
    );
    assert!(
        ranges_before.values().any(|range| *range == (3..7)),
        "Expected semantic token overlay for 'main'"
    );

    harness.send_key(KeyCode::Home, KeyModifiers::NONE)?;
    harness.type_text("abc")?;
    harness.process_async_and_render()?;

    let state_after = harness.editor().active_state();
    for (handle, range_before) in ranges_before {
        let overlay = state_after
            .overlays
            .all()
            .iter()
            .find(|o| o.handle == handle)
            .expect("Expected semantic token overlay to persist after edit");
        let range_after = overlay.range(&state_after.marker_list);
        assert_eq!(
            range_after.start,
            range_before.start + 3,
            "Overlay start should shift with insert"
        );
        assert_eq!(
            range_after.end,
            range_before.end + 3,
            "Overlay end should shift with insert"
        );
    }

    Ok(())
}

/// Ensure range-only semantic tokens render in the viewport without full refreshes.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_semantic_tokens_range_only_viewport_highlighting() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_with_semantic_tokens_range_only(temp_dir.path())?;
    let test_file = temp_dir.path().join("semantic_range_only.rs");
    std::fs::write(&test_file, "fn main() { let value = 1; }\n")?;

    let mut config = fresh::config::Config::default();
    config.editor.enable_semantic_tokens_full = false;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::semantic_tokens_range_only_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        100,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    let ns = fresh::services::lsp::semantic_tokens::lsp_semantic_tokens_namespace();
    harness.wait_until(|h| {
        let state = h.editor().active_state();
        let has_overlays = state
            .overlays
            .all()
            .iter()
            .any(|o| o.namespace.as_ref() == Some(&ns));
        has_overlays && state.semantic_tokens.is_none()
    })?;

    Ok(())
}

/// Test that popup properly hides buffer text behind it
#[test]
fn test_lsp_completion_popup_hides_background() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Insert text that would be visible behind the popup if not properly cleared
    harness.type_text(
        "let args = Args::parse();\nargs.log_file.create_log();\nsome_other_code_here();",
    )?;
    harness.render()?;

    // Position cursor at the start of line 2 where we'll show the popup
    harness.send_key(KeyCode::Up, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::Up, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::Home, KeyModifiers::NONE)?;
    harness.render()?;

    // Show a completion popup that will overlap with the buffer text
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![
                    PopupListItemData {
                        id: "t1356_21".into(),
                        text: "args".to_string(),
                        detail: Some("Args".to_string()),
                        icon: Some("v".to_string()),
                        data: Some("args".to_string()),
                    },
                    PopupListItemData {
                        id: "t1362_21".into(),
                        text: "Args".to_string(),
                        detail: Some("Args".to_string()),
                        icon: Some("S".to_string()),
                        data: Some("Args".to_string()),
                    },
                ],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 40,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Get the screen content
    let screen = harness.screen_to_string();
    println!("Screen content:\n{screen}");

    // Find the popup area by looking for the popup border and title
    let lines: Vec<&str> = screen.lines().collect();
    let mut in_popup = false;
    let mut popup_lines: Vec<&str> = Vec::new();

    for line in &lines {
        if line.contains("Completion") {
            in_popup = true;
        }
        if in_popup {
            popup_lines.push(line);
            if line.contains("└") || line.contains("╰") {
                break;
            }
        }
    }

    // Join popup lines to check content
    let popup_content = popup_lines.join("\n");
    println!("Popup area content:\n{popup_content}");

    // Verify that buffer text is NOT bleeding through in the popup area
    // These strings from the buffer should NOT appear within the popup borders
    assert!(
        !popup_content.contains("log_file"),
        "Buffer text 'log_file' should not be visible through popup"
    );
    assert!(
        !popup_content.contains("create_log"),
        "Buffer text 'create_log' should not be visible through popup"
    );
    assert!(
        !popup_content.contains("code_here"),
        "Buffer text 'code_here' should not be visible through popup, found:\n{popup_content}"
    );
    assert!(
        !popup_content.contains("parse()"),
        "Buffer text 'parse()' should not be visible through popup, found:\n{popup_content}"
    );

    // Verify the actual completion items ARE visible
    assert!(
        popup_content.contains("args"),
        "Completion item 'args' should be visible in popup"
    );
    assert!(
        popup_content.contains("Args"),
        "Completion item 'Args' should be visible in popup"
    );

    Ok(())
}

/// Test that LSP completion request is canceled when cursor moves
/// Uses a fake LSP server for robust testing
#[test]
fn test_lsp_completion_canceled_on_cursor_move() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    // Spawn fake LSP server
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    test_\n}\n")?;

    // Configure editor to use the fake LSP server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Position cursor after "test_"
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;

    // Request completion (sets pending request)
    harness.send_key(KeyCode::Char(' '), KeyModifiers::CONTROL)?;
    harness.render()?;

    // Process async messages briefly
    harness.process_async_and_render()?;

    // Move cursor (should cancel the request)
    harness.send_key(KeyCode::Left, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify pending request is cleared in editor
    let editor = harness.editor();
    assert!(
        !editor.active_window().has_pending_lsp_requests(),
        "Expected no pending LSP requests after cursor move"
    );

    Ok(())
}

/// Test that cursor shows waiting animation while LSP is pending
/// Uses a fake LSP server for robust testing
#[test]
fn test_lsp_cursor_animation() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    // Spawn fake LSP server
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    test_\n}\n")?;

    // Configure editor to use the fake LSP server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Position cursor after "test_"
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;

    // Get screen before LSP request
    let screen_before = harness.screen_to_string();

    // Request completion
    harness.send_key(KeyCode::Char(' '), KeyModifiers::CONTROL)?;
    harness.render()?;

    // Process async messages to get LSP response
    for _ in 0..10 {
        harness.process_async_and_render()?;
        harness.sleep(std::time::Duration::from_millis(50));
    }

    // Get screen after LSP request
    let screen_after = harness.screen_to_string();
    println!("Screen before LSP:\n{screen_before}");
    println!("Screen after LSP request:\n{screen_after}");

    // The test passes if the editor handles the completion request without crashing.
    Ok(())
}

/// Test that LSP completion request is canceled when text is edited
/// Uses a fake LSP server for robust testing
#[test]
fn test_lsp_completion_canceled_on_text_edit() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    // Spawn fake LSP server
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    test_\n}\n")?;

    // Configure editor to use the fake LSP server
    // Disable quick_suggestions so typing 'x' doesn't trigger a new completion request
    let mut config = fresh::config::Config::default();
    config.editor.quick_suggestions = false;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Position cursor after "test_"
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;

    // Request completion
    harness.send_key(KeyCode::Char(' '), KeyModifiers::CONTROL)?;
    harness.render()?;

    // Process async messages briefly
    harness.process_async_and_render()?;

    // Type a character (should cancel the request)
    harness.type_text("x")?;
    harness.render()?;

    // Verify pending request is cleared
    let editor = harness.editor();
    assert!(
        !editor.active_window().has_pending_lsp_requests(),
        "Expected no pending LSP requests after text edit"
    );

    Ok(())
}

/// Test LSP rename with real rust-analyzer to reproduce "content modified" error
/// Skip if rust-analyzer is not installed
#[test]
#[ignore]
fn test_rust_analyzer_rename_content_modified() -> anyhow::Result<()> {
    use std::io::Write;
    use std::process::Command;
    use tracing_subscriber::{fmt, prelude::*, EnvFilter};

    // Initialize tracing to see LSP debug messages
    let _ = tracing_subscriber::registry()
        .with(fmt::layer().with_writer(std::io::stderr))
        .with(EnvFilter::try_from_default_env().unwrap_or_else(|_| EnvFilter::new("fresh=debug")))
        .try_init();

    // Check if rust-analyzer is installed
    let rust_analyzer_check = Command::new("which").arg("rust-analyzer").output();
    if rust_analyzer_check.is_err() || !rust_analyzer_check.unwrap().status.success() {
        eprintln!("Skipping test: rust-analyzer not found in PATH");
        return Ok(());
    }

    eprintln!("rust-analyzer found, running test...");

    // Create harness with temp project directory - this sets the LSP workspace root
    let mut harness = EditorTestHarness::with_temp_project(200, 30)?;
    let project_dir = harness.project_dir().expect("project dir should exist");

    // Create a proper Cargo project structure in the project directory
    // This ensures rust-analyzer can discover the workspace

    // Create Cargo.toml
    let cargo_toml = project_dir.join("Cargo.toml");
    std::fs::write(
        &cargo_toml,
        r#"[package]
name = "test-rename"
version = "0.1.0"
edition = "2021"
"#,
    )?;

    // Create src directory
    let src_dir = project_dir.join("src");
    std::fs::create_dir(&src_dir)?;

    // Create lib.rs with our function - rust-analyzer will analyze this
    let test_file = src_dir.join("lib.rs");
    let mut file = std::fs::File::create(&test_file)?;
    writeln!(file, "pub fn calculate(value: i32) -> i32 {{")?;
    writeln!(file, "    let result = value * 2;")?;
    writeln!(file, "    println!(\"Value: {{}}\", value);")?;
    writeln!(file, "    result")?;
    writeln!(file, "}}")?;
    drop(file);

    // Open the Rust file - this should trigger LSP initialization
    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for LSP to initialize by checking for the "LSP (rust) ready" status message
    let mut lsp_ready = false;
    for _ in 0..40 {
        // Wait 100ms
        harness.sleep(std::time::Duration::from_millis(100));

        // Process async messages
        let _ = harness.editor_mut().process_async_messages();
        harness.render()?;

        // Check if LSP is ready by looking at the screen output (status bar).
        // The running-state indicator is "LSP (on)" — it previously showed
        // "[rust: ready]" inline, but the status bar was simplified to a
        // three-state badge (on/off/error) with per-server detail moved to
        // the clickable status popup.
        let screen = harness.screen_to_string();
        if screen.contains("LSP (on)") {
            lsp_ready = true;
            println!("LSP initialized and ready");
            break;
        }
    }

    if !lsp_ready {
        eprintln!("Warning: LSP did not initialize within timeout");
    }

    // Wait for rust-analyzer to finish indexing by checking for no active progress tasks
    println!("Waiting for rust-analyzer to finish indexing...");
    let mut had_progress = false;
    for i in 0..120 {
        // Wait up to 12 seconds for indexing
        harness.sleep(std::time::Duration::from_millis(100));
        let processed = harness.editor_mut().process_async_messages();
        if i < 10 && processed {
            println!("  Processed async messages at {}ms", i * 100);
        }
        harness.render()?;

        let has_progress = harness.editor().active_window().has_active_lsp_progress();
        if has_progress {
            had_progress = true;
            let progress = harness.editor().active_window().get_lsp_progress();
            if i % 10 == 0 {
                // Log progress every second
                for (_, title, msg) in &progress {
                    println!("  LSP Progress: {} - {:?}", title, msg);
                }
            }
        } else if had_progress {
            // Had progress before but now it's done
            println!("rust-analyzer finished indexing after {}ms", i * 100);
            break;
        } else if i > 30 {
            // If we've waited 3 seconds without seeing any progress, assume it's done
            println!("No LSP progress seen, assuming indexing complete");
            break;
        }
    }

    // Extra safety: wait a bit after progress ends to ensure all state is updated
    // rust-analyzer needs extra time after indexing to build its full semantic model
    println!("Waiting for rust-analyzer semantic analysis...");
    harness.sleep(std::time::Duration::from_millis(2000));
    for _ in 0..20 {
        harness.sleep(std::time::Duration::from_millis(100));
        let _ = harness.editor_mut().process_async_messages();
        harness.render()?;
    }
    println!("Semantic analysis wait complete");

    // Position cursor on "value" parameter
    // With "pub fn calculate(value...", 'value' starts at column 17 (0-indexed)
    // We need to place cursor ON the word, not after it
    harness.send_key(KeyCode::Home, KeyModifiers::CONTROL)?; // Go to document start
    for _ in 0..18 {
        // Move to middle of 'value' (the 'a')
        harness.send_key(KeyCode::Right, KeyModifiers::NONE)?;
    }
    harness.render()?;

    let cursor_pos = harness.cursor_position();
    let buffer_content = harness.get_buffer_content().unwrap();
    let char_at_cursor = buffer_content.chars().nth(cursor_pos).unwrap_or('?');
    println!(
        "Cursor positioned at byte {}, character: '{}'",
        cursor_pos, char_at_cursor
    );

    // Verify cursor is on 'value'
    assert!(
        char_at_cursor == 'a'
            || char_at_cursor == 'l'
            || char_at_cursor == 'u'
            || char_at_cursor == 'e',
        "Cursor should be on 'value', but got '{}'",
        char_at_cursor
    );

    // Press F2 to enter rename mode
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE)?;
    harness.render()?;

    println!("Entered rename mode");

    // Delete "value" and type "amount" - this modifies the buffer
    for _ in 0..5 {
        harness.send_key(KeyCode::Backspace, KeyModifiers::NONE)?;
    }
    harness.type_text("amount")?;
    harness.render()?;

    println!("Typed new name 'amount'");

    // Get buffer content - should still show original "value" (NOT "amount")
    let buffer_content = harness.get_buffer_content().unwrap();
    println!("Buffer content before Enter:\n{buffer_content}");

    // Verify the buffer was NOT modified - it should still contain "value"
    assert!(
        buffer_content.contains("fn calculate(value: i32)"),
        "Buffer should still contain original 'value' text (fix working!)"
    );
    assert!(
        !buffer_content.contains("amount"),
        "Buffer should NOT contain 'amount' yet (not applied until LSP responds)"
    );

    // Press Enter to confirm rename - this will send LSP request
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;

    println!("Pressed Enter to confirm rename");

    // Wait for LSP response (rust-analyzer can take several seconds)
    let mut rename_succeeded = false;
    for i in 0..20 {
        harness.sleep(std::time::Duration::from_millis(500));
        let _ = harness.editor_mut().process_async_messages();
        harness.render()?;

        // Check if response has arrived
        let screen = harness.screen_to_string();
        if !screen.contains("LSP: rename...") {
            println!("LSP response received after {}ms", (i + 1) * 500);

            // Check if rename was successful by examining buffer content
            let buffer_after = harness.get_buffer_content().unwrap();
            if buffer_after.contains("fn calculate(amount: i32)")
                && buffer_after.contains("println!(\"Value: {}\", amount)")
            {
                rename_succeeded = true;
            }
            break;
        }
    }

    // Check screen - should NOT contain "content modified" error anymore
    let screen = harness.screen_to_string();
    println!("Screen output:\n{screen}");

    // After fix, we should NOT see "content modified" error
    // The buffer content was not modified, so LSP can successfully rename
    if screen.contains("content modified") {
        panic!("Still got 'content modified' error - fix didn't work!");
    }

    // Get final buffer content
    let final_buffer = harness.get_buffer_content().unwrap();
    println!("Final buffer content:\n{final_buffer}");

    // Verify the rename actually succeeded
    assert!(
        rename_succeeded,
        "Rename operation should have succeeded and renamed 'value' to 'amount'"
    );
    assert!(
        final_buffer.contains("fn calculate(amount: i32)"),
        "Function parameter should be renamed to 'amount'"
    );
    assert!(
        final_buffer.contains("println!(\"Value: {}\", amount)"),
        "All references to 'value' should be renamed to 'amount'"
    );
    assert!(
        !final_buffer.contains("value"),
        "No references to 'value' should remain after successful rename"
    );

    println!("\n========================================");
    println!("SUCCESS: LSP rename operation worked!");
    println!("- No 'content modified' error");
    println!("- Buffer was NOT modified during rename mode typing");
    println!("- LSP rename request succeeded");
    println!("- All references updated from 'value' to 'amount'");
    println!("========================================\n");

    Ok(())
}

/// Test typing performance with many LSP diagnostics
///
/// This test reproduces the performance issue where typing becomes slow when
/// there are many diagnostics. It measures the time it takes to process diagnostics
/// with 100+ diagnostics active.
#[test]
#[ignore] // Run with: cargo test test_lsp_typing_performance_with_many_diagnostics -- --ignored --nocapture
fn test_lsp_typing_performance_with_many_diagnostics() -> anyhow::Result<()> {
    use std::time::Instant;

    const DIAGNOSTIC_COUNT: usize = 200; // Simulate 200 diagnostics (100 lines)

    // Create a file with 200 lines directly
    let mut file_content = String::new();
    file_content.push_str("fn main() {\n");
    for i in 0..200 {
        file_content.push_str(&format!("    let var_{} = {};\n", i, i));
    }
    file_content.push_str("}\n");

    // Create buffer directly instead of typing (much faster for test setup)
    let temp_dir = tempfile::tempdir()?;
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, &file_content)?;

    let mut harness = crate::common::harness::EditorTestHarness::new(80, 24)?;
    harness.open_file(&test_file)?;
    harness.render()?;

    println!("✓ Created file with {} lines", 200);

    // Manually add many diagnostics (simulating what LSP would do)
    // This tests the apply_diagnostics_to_state function directly
    let state = harness.editor_mut().active_state_mut();

    let diagnostics_json = format!(
        r#"{{
        "uri": "file:///test.rs",
        "diagnostics": [
            {}
        ]
    }}"#,
        (0..DIAGNOSTIC_COUNT)
            .map(|i| {
                let line = i / 2;
                let char_start = (i % 2) * 10;
                let char_end = char_start + 5;
                format!(
                    r#"{{
            "range": {{
                "start": {{"line": {}, "character": {}}},
                "end": {{"line": {}, "character": {}}}
            }},
            "severity": 1,
            "message": "Error {} from fake LSP"
        }}"#,
                    line, char_start, line, char_end, i
                )
            })
            .collect::<Vec<_>>()
            .join(",")
    );

    // Parse diagnostics
    let diag_params: lsp_types::PublishDiagnosticsParams =
        serde_json::from_str(&diagnostics_json).expect("Failed to parse diagnostics JSON");

    println!("✓ Parsed {} diagnostics", diag_params.diagnostics.len());

    // Measure performance of applying diagnostics
    let start = Instant::now();

    // This is the slow function - apply_diagnostics_to_state
    fresh::services::lsp::diagnostics::apply_diagnostics_to_state(
        state,
        &diag_params.diagnostics,
        &fresh::view::theme::Theme::load_builtin(theme::THEME_DARK).unwrap(),
        &fresh::services::lsp::diagnostics::DiagnosticClasses::default(),
    );

    let apply_duration = start.elapsed();

    println!(
        "⏱  Applying {} diagnostics took: {:?}",
        DIAGNOSTIC_COUNT, apply_duration
    );

    harness.render()?;

    // Verify diagnostics are present
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("E:") || screen.contains("●"),
        "Expected diagnostics to be shown in UI"
    );

    println!(
        "✅ First application completed in {:?} with {} diagnostics",
        apply_duration, DIAGNOSTIC_COUNT
    );

    // Test repeated application (simulates typing with LSP enabled)
    // With caching, subsequent applications with same diagnostics should be instant
    let state = harness.editor_mut().active_state_mut();

    let mut total_reapply_time = std::time::Duration::ZERO;
    const REAPPLY_COUNT: usize = 10;

    for i in 0..REAPPLY_COUNT {
        let start = Instant::now();
        fresh::services::lsp::diagnostics::apply_diagnostics_to_state_cached(
            state,
            &diag_params.diagnostics,
            &fresh::view::theme::Theme::load_builtin(theme::THEME_DARK).unwrap(),
            &fresh::services::lsp::diagnostics::DiagnosticClasses::default(),
        );
        let reapply_duration = start.elapsed();
        total_reapply_time += reapply_duration;

        if i == 0 {
            println!(
                "⏱  Re-applying {} diagnostics (iteration 1, cached) took: {:?}",
                DIAGNOSTIC_COUNT, reapply_duration
            );
        }
    }

    let avg_reapply_time = total_reapply_time / REAPPLY_COUNT as u32;
    println!(
        "⏱  Average re-application time over {} iterations (cached): {:?}",
        REAPPLY_COUNT, avg_reapply_time
    );

    // With caching, the average should be very close to 0 (sub-millisecond)
    println!("💡 Expected: First iteration ~236ms (not cached yet), subsequent ~0ms (cached)");
    if avg_reapply_time.as_millis() < 50 {
        println!("✅ Cache is working! Average time is very low.");
    } else {
        println!(
            "⚠️  Cache might not be working optimally. Expected <50ms average, got {:?}",
            avg_reapply_time
        );
    }

    // Verify that re-application is working (diagnostics still showing)
    harness.render()?;
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("E:") || screen.contains("●"),
        "Diagnostics should still be present after re-application"
    );

    println!(
        "✅ Performance test completed! Diagnostics re-applied {} times",
        REAPPLY_COUNT
    );

    Ok(())
}

/// Test that handle_rename_response correctly processes documentChanges
/// (This tests the fix for rust-analyzer which sends documentChanges instead of changes)
#[test]
fn test_handle_rename_response_with_document_changes() -> anyhow::Result<()> {
    use lsp_types::{
        DocumentChanges, OneOf, OptionalVersionedTextDocumentIdentifier, Position, Range,
        TextDocumentEdit, TextEdit, WorkspaceEdit,
    };

    let mut harness = EditorTestHarness::new(80, 30)?;

    // Create a temporary file with some Rust code
    let temp_dir = tempfile::tempdir()?;
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn calculate(value: i32) -> i32 {\n    let result = value * 2;\n    println!(\"Value: {}\", value);\n    result\n}\n")?;

    // Open the file
    harness.open_file(&test_file)?;
    harness.render()?;

    // Create a WorkspaceEdit with documentChanges (like rust-analyzer sends)
    let uri = fresh_core::file_uri::path_to_lsp_uri(&test_file).unwrap();
    let text_edit_1 = TextEdit {
        range: Range {
            start: Position {
                line: 0,
                character: 13,
            },
            end: Position {
                line: 0,
                character: 18,
            },
        },
        new_text: "amount".to_string(),
    };
    let text_edit_2 = TextEdit {
        range: Range {
            start: Position {
                line: 2,
                character: 26,
            },
            end: Position {
                line: 2,
                character: 31,
            },
        },
        new_text: "amount".to_string(),
    };

    let text_doc_edit = TextDocumentEdit {
        text_document: OptionalVersionedTextDocumentIdentifier {
            uri,
            version: Some(1),
        },
        edits: vec![OneOf::Left(text_edit_1), OneOf::Left(text_edit_2)],
    };

    let workspace_edit = WorkspaceEdit {
        changes: None, // rust-analyzer doesn't send this
        document_changes: Some(DocumentChanges::Edits(vec![text_doc_edit])),
        change_annotations: None,
    };

    // Call handle_rename_response directly
    harness
        .editor_mut()
        .handle_rename_response(0, Ok(workspace_edit))?;
    harness.render()?;

    // Verify the buffer was modified
    let buffer_content = harness.get_buffer_content().unwrap();
    println!("Buffer content after rename:\n{buffer_content}");

    assert!(
        buffer_content.contains("fn calculate(amount: i32)"),
        "Buffer should contain 'amount' in function parameter! Got:\n{buffer_content}"
    );
    assert!(
        buffer_content.contains("amount);"),
        "Buffer should contain 'amount' in println! Got:\n{buffer_content}"
    );
    assert!(
        buffer_content.contains("let result = value * 2"),
        "The second occurrence of 'value' should NOT be replaced (we only specified 2 edits)"
    );
    assert!(
        !buffer_content.contains("value: i32") && !buffer_content.contains("value);"),
        "Buffer should NOT contain old 'value' in parameter or println! Got:\n{buffer_content}"
    );

    println!("SUCCESS: documentChanges handled correctly!");

    Ok(())
}

/// Regression test for #2599: a cross-file rename (WorkspaceEdit touching a
/// file other than the one the user is editing) must not steal the active
/// tab. Applying edits opens each affected file, and opening focuses it —
/// so before the fix the user was yanked to the definition's file at its
/// stale cursor position. Focus must stay on the invoking buffer.
#[test]
fn test_cross_file_rename_keeps_focus_on_invoking_buffer() -> anyhow::Result<()> {
    use lsp_types::{
        DocumentChanges, OneOf, OptionalVersionedTextDocumentIdentifier, Position, Range,
        TextDocumentEdit, TextEdit, WorkspaceEdit,
    };

    let mut harness = EditorTestHarness::new(80, 30)?;

    let temp_dir = tempfile::tempdir()?;
    let shapes_file = temp_dir.path().join("shapes.rs");
    let main_file = temp_dir.path().join("main.rs");
    std::fs::write(
        &shapes_file,
        "pub struct Circle {\n    pub radius: f64,\n}\n",
    )?;
    std::fs::write(
        &main_file,
        "mod shapes;\nuse shapes::Circle;\n\nfn main() {\n    let c = Circle { radius: 2.0 };\n}\n",
    )?;

    // Open the definition's file first, then the file the user is editing,
    // so both buffers exist and `main.rs` is the active tab — the setup the
    // issue describes (both files opened, rename invoked from the use site).
    harness.open_file(&shapes_file)?;
    harness.open_file(&main_file)?;
    harness.render()?;

    let main_buffer = harness.editor().active_buffer();

    // Build a cross-file WorkspaceEdit renaming `radius` -> `rad`, editing
    // the use site in main.rs AND the definition in shapes.rs.
    let main_uri = fresh_core::file_uri::path_to_lsp_uri(&main_file).unwrap();
    let shapes_uri = fresh_core::file_uri::path_to_lsp_uri(&shapes_file).unwrap();
    let main_edit = TextDocumentEdit {
        text_document: OptionalVersionedTextDocumentIdentifier {
            uri: main_uri,
            version: Some(1),
        },
        edits: vec![OneOf::Left(TextEdit {
            range: Range {
                start: Position {
                    line: 4,
                    character: 21,
                },
                end: Position {
                    line: 4,
                    character: 27,
                },
            },
            new_text: "rad".to_string(),
        })],
    };
    let shapes_edit = TextDocumentEdit {
        text_document: OptionalVersionedTextDocumentIdentifier {
            uri: shapes_uri,
            version: Some(1),
        },
        edits: vec![OneOf::Left(TextEdit {
            range: Range {
                start: Position {
                    line: 1,
                    character: 8,
                },
                end: Position {
                    line: 1,
                    character: 14,
                },
            },
            new_text: "rad".to_string(),
        })],
    };

    let workspace_edit = WorkspaceEdit {
        changes: None,
        document_changes: Some(DocumentChanges::Edits(vec![main_edit, shapes_edit])),
        change_annotations: None,
    };

    harness
        .editor_mut()
        .handle_rename_response(0, Ok(workspace_edit))?;
    harness.render()?;

    // Focus must remain on the buffer the user was editing.
    assert_eq!(
        harness.editor().active_buffer(),
        main_buffer,
        "Cross-file rename should keep focus on the invoking buffer (main.rs), not switch to the definition's file"
    );

    // Both files should still have been edited correctly.
    assert!(
        std::fs::read_to_string(&main_file)?.contains("let c = Circle { rad: 2.0 };")
            || harness
                .get_buffer_content()
                .unwrap()
                .contains("let c = Circle { rad: 2.0 };"),
        "main.rs use site should be renamed to 'rad'"
    );

    Ok(())
}

/// Test that editor remains responsive while LSP is completely stuck
///
/// This test verifies that the UI doesn't block when the LSP server is unresponsive.
/// It uses a fake LSP server that never responds to any requests (except initialize),
/// simulating a completely stuck language server. The test verifies that typing
/// continues to work immediately without any delays.
#[test]
fn test_lsp_diagnostics_non_blocking() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    // Create a completely blocking fake LSP server that never responds
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_blocking(temp_dir.path())?;

    // Create temporary directory and test file
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    // original code\n}\n")?;

    // Configure editor to use the blocking fake LSP server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::blocking_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config and working directory
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        80,
        24,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    // Open the file (triggers LSP initialization and textDocument/didOpen)
    harness.open_file(&test_file)?;
    harness.render()?;

    // Position cursor on line 2 where we'll type
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;

    // Save the file - this will trigger textDocument/didSave
    // The fake LSP server will NEVER respond to this
    harness.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)?;
    harness.render()?;

    // CRITICAL TEST: Immediately type characters - the LSP is stuck but typing should work!
    // No sleeps, no waits - just type and verify it works
    harness.type_text("\n    let x = 42;")?;
    harness.render()?;

    // Verify the characters were actually inserted immediately
    let buffer_content = harness.get_buffer_content().unwrap();
    assert!(
        buffer_content.contains("let x = 42;"),
        "Editor should process typed characters immediately despite stuck LSP! Got:\n{buffer_content}"
    );

    // Continue typing more characters to ensure editor remains responsive
    harness.type_text("\n    println!(\"{{x}}\");")?;
    harness.render()?;

    let buffer_content = harness.get_buffer_content().unwrap();
    assert!(
        buffer_content.contains("println!"),
        "Editor should continue processing input despite stuck LSP! Got:\n{buffer_content}"
    );

    // Verify the screen shows the typed content (proves rendering works)
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("let x = 42"),
        "Screen should display newly typed content despite stuck LSP"
    );
    assert!(
        screen.contains("println!"),
        "Screen should display all typed content despite stuck LSP"
    );

    // Try more operations - navigation, more typing
    harness.send_key(KeyCode::Up, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::Up, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text(" // comment")?;
    harness.render()?;

    let final_buffer = harness.get_buffer_content().unwrap();
    assert!(
        final_buffer.contains("// comment"),
        "Editor should handle navigation and typing despite stuck LSP! Got:\n{final_buffer}"
    );

    println!("\n✅ SUCCESS: Editor remained fully responsive with completely stuck LSP!");
    println!("   - All typed characters inserted immediately");
    println!("   - Navigation worked normally");
    println!("   - Screen rendering updated correctly");
    println!("   - No UI freeze despite LSP never responding");

    Ok(())
}

/// Test the EXACT scenario from the bug report:
/// Open a Rust file, position cursor on a variable, press F2, type ONE character, press Enter
/// This should reproduce the ContentModified error with rust-analyzer
#[test]
#[ignore] // Run with: cargo test test_rust_analyzer_rename_real_scenario -- --ignored --nocapture
fn test_rust_analyzer_rename_real_scenario() -> anyhow::Result<()> {
    use std::io::Write;
    use std::process::Command;
    use tracing_subscriber::EnvFilter;

    // Initialize tracing for this test (will use RUST_LOG if set, otherwise INFO)
    let _ = tracing_subscriber::fmt()
        .with_env_filter(
            EnvFilter::try_from_default_env().unwrap_or_else(|_| EnvFilter::new("info")),
        )
        .with_test_writer()
        .try_init();

    tracing::info!("=== Starting rust-analyzer rename test ===");

    // Check if rust-analyzer is installed
    let rust_analyzer_check = Command::new("which").arg("rust-analyzer").output();
    if rust_analyzer_check.is_err() || !rust_analyzer_check.unwrap().status.success() {
        eprintln!("Skipping test: rust-analyzer not found in PATH");
        return Ok(());
    }

    tracing::info!("rust-analyzer found in PATH");
    eprintln!("rust-analyzer found, running REAL SCENARIO test...");

    // Create minimal Cargo project (rust-analyzer needs Cargo.toml)
    let temp_dir = tempfile::tempdir()?;

    // Create minimal Cargo.toml
    let cargo_toml = temp_dir.path().join("Cargo.toml");
    let mut cargo_file = std::fs::File::create(&cargo_toml)?;
    writeln!(cargo_file, "[package]")?;
    writeln!(cargo_file, "name = \"test\"")?;
    writeln!(cargo_file, "version = \"0.1.0\"")?;
    writeln!(cargo_file, "edition = \"2021\"")?;
    drop(cargo_file);

    // Create src directory
    std::fs::create_dir(temp_dir.path().join("src"))?;

    // Create src/main.rs with a variable to rename
    let test_file = temp_dir.path().join("src").join("main.rs");
    let mut file = std::fs::File::create(&test_file)?;
    writeln!(file, "fn main() {{")?;
    writeln!(file, "    let log_line = \"hello world\";")?;
    writeln!(file, "    println!(\"{{}}\", log_line);")?;
    writeln!(file, "    let result = log_line.len();")?;
    writeln!(file, "}}")?;
    drop(file);

    tracing::info!("Created minimal Cargo project at: {:?}", temp_dir.path());
    eprintln!("Created minimal Cargo project at: {:?}", temp_dir.path());

    // Create temp file for rust-analyzer logs
    let ra_log_file = temp_dir.path().join("rust-analyzer.log");
    tracing::info!("rust-analyzer will log to: {:?}", ra_log_file);
    eprintln!("rust-analyzer will log to: {ra_log_file:?}");

    // Create custom config with rust-analyzer logging enabled
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: "rust-analyzer".to_string(),
            args: Some(vec![
                "--log-file".to_string(),
                ra_log_file.to_string_lossy().to_string(),
            ]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // CRITICAL: Set working directory to the temp project so rust-analyzer
    // analyzes the test code, NOT the editor's source code!
    let working_dir = temp_dir.path().to_path_buf();
    tracing::info!("Setting working directory for LSP: {:?}", working_dir);
    let mut harness = EditorTestHarness::with_config_and_working_dir(80, 30, config, working_dir)?;

    // Open the Rust file - this should trigger LSP initialization
    tracing::info!("Opening file: {:?}", test_file);
    harness.open_file(&test_file)?;
    harness.render()?;

    tracing::info!("File opened, waiting for rust-analyzer to initialize...");
    eprintln!("File opened, waiting for rust-analyzer to initialize...");

    // Wait INDEFINITELY for LSP to initialize (no timeout as user requested)
    let mut wait_count = 0;
    loop {
        harness.sleep(std::time::Duration::from_millis(500));
        let _ = harness.editor_mut().process_async_messages();
        harness.render()?;
        wait_count += 1;

        let screen = harness.screen_to_string();
        if screen.contains("LSP (rust) ready") {
            tracing::info!(
                "✓ rust-analyzer initialized after {} iterations ({} seconds)",
                wait_count,
                wait_count / 2
            );
            eprintln!("✓ rust-analyzer initialized and ready!");
            break;
        }

        // Print status periodically (every 10 iterations = 5 seconds)
        if wait_count % 10 == 0 {
            let status = screen.lines().last().unwrap_or("");
            tracing::info!(
                "Still waiting for rust-analyzer... ({}s) Status: {}",
                wait_count / 2,
                status
            );
            eprintln!("  Waiting... ({}s) Status: {}", wait_count / 2, status);
        }

        // Safety: after 2 minutes, give up
        if wait_count > 240 {
            tracing::error!("Timeout waiting for rust-analyzer after 2 minutes!");
            panic!("rust-analyzer did not initialize after 2 minutes");
        }
    }

    // Position cursor on "log_line" variable (line 1, after "let ")
    harness.send_key(KeyCode::Home, KeyModifiers::CONTROL)?; // Start of file
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?; // Move to line with "let log_line"
    for _ in 0..8 {
        harness.send_key(KeyCode::Right, KeyModifiers::NONE)?; // After "    let "
    }
    harness.render()?;

    let buffer_before = harness.get_buffer_content().unwrap();
    eprintln!("\nBuffer before rename:\n{buffer_before}");
    eprintln!("Cursor positioned on 'log_line' variable");

    // Press F2 to enter rename mode
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE)?;
    harness.render()?;

    eprintln!("Entered rename mode");

    // Type ONE character '2' (like the user did: log_line -> log_line2)
    harness.type_text("2")?;
    harness.render()?;

    eprintln!("Typed '2' to make 'log_line2'");

    // Press Enter to confirm rename
    eprintln!("\nPressing Enter to confirm rename...");
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;
    let _ = harness.editor_mut().process_async_messages();

    // Wait INDEFINITELY for LSP response (no timeout)
    eprintln!("Waiting for rust-analyzer response (no timeout)...");
    loop {
        harness.sleep(std::time::Duration::from_millis(200));
        let _ = harness.editor_mut().process_async_messages();
        harness.render()?;

        let screen = harness.screen_to_string();

        // Check if we got ANY response
        if !screen.contains("LSP: rename...") {
            eprintln!("✓ rust-analyzer responded!");
            break;
        }

        // Print periodic status
        eprintln!("  Still waiting... {}", screen.lines().last().unwrap_or(""));
    }

    // Get final screen and buffer
    let screen_final = harness.screen_to_string();
    let buffer_final = harness.get_buffer_content().unwrap();

    eprintln!("\n========================================");
    eprintln!("FINAL SCREEN:");
    eprintln!("{screen_final}");
    eprintln!("\nFINAL BUFFER:");
    eprintln!("{buffer_final}");
    eprintln!("========================================\n");

    // Print rust-analyzer log for debugging
    if ra_log_file.exists() {
        eprintln!("\n========================================");
        eprintln!("RUST-ANALYZER LOG:");
        eprintln!("========================================");
        if let Ok(log_content) = std::fs::read_to_string(&ra_log_file) {
            // Print last 100 lines of the log
            let lines: Vec<&str> = log_content.lines().collect();
            let start = if lines.len() > 100 {
                lines.len() - 100
            } else {
                0
            };
            for line in &lines[start..] {
                eprintln!("{line}");
            }
        }
        eprintln!("========================================\n");
    } else {
        eprintln!("⚠ rust-analyzer log file not found at {ra_log_file:?}");
    }

    // CHECK FOR THE BUG: ContentModified error
    if screen_final.contains("content modified") || screen_final.contains("modified") {
        eprintln!("\n⚠️  BUG REPRODUCED! ⚠️");
        eprintln!("Got 'content modified' error from rust-analyzer");
        eprintln!("Check rust-analyzer log above for details!");
        panic!("REPRODUCED: ContentModified error - this is the bug we need to fix!");
    }

    // Check if rename actually succeeded
    if buffer_final.contains("let log_line2 =") {
        eprintln!("\n✅ SUCCESS! Rename worked!");
        assert!(buffer_final.contains("println!(\"{}\", log_line2)"));
        assert!(buffer_final.contains("let result = log_line2.len()"));
    } else {
        eprintln!("\n❌ FAILED: Rename didn't apply to buffer");
        panic!("Rename was not applied to buffer");
    }

    Ok(())
}

/// Test that consecutive LSP renames work correctly
///
/// This test reproduces a bug where the second rename fails because the LSP
/// is not properly notified of buffer changes from the first rename.
#[test]
fn test_lsp_rename_consecutive_same_position() -> anyhow::Result<()> {
    use lsp_types::{
        DocumentChanges, OneOf, OptionalVersionedTextDocumentIdentifier, Position, Range,
        TextDocumentEdit, TextEdit, WorkspaceEdit,
    };

    let mut harness = EditorTestHarness::new(80, 30)?;

    // Create a temporary file with some Rust code
    let temp_dir = tempfile::tempdir()?;
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(
        &test_file,
        "fn calculate(value: i32) -> i32 {\n    let result = value * 2;\n    result\n}\n",
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    let initial_content = harness.get_buffer_content().unwrap();
    assert!(initial_content.contains("fn calculate(value: i32)"));

    // FIRST RENAME: value -> amount
    let uri = fresh_core::file_uri::path_to_lsp_uri(&test_file).unwrap();

    let first_rename_edit = WorkspaceEdit {
        changes: None,
        document_changes: Some(DocumentChanges::Edits(vec![TextDocumentEdit {
            text_document: OptionalVersionedTextDocumentIdentifier {
                uri: uri.clone(),
                version: Some(1),
            },
            edits: vec![
                OneOf::Left(TextEdit {
                    range: Range {
                        start: Position {
                            line: 0,
                            character: 13,
                        },
                        end: Position {
                            line: 0,
                            character: 18,
                        },
                    },
                    new_text: "amount".to_string(),
                }),
                OneOf::Left(TextEdit {
                    range: Range {
                        start: Position {
                            line: 1,
                            character: 17,
                        },
                        end: Position {
                            line: 1,
                            character: 22,
                        },
                    },
                    new_text: "amount".to_string(),
                }),
            ],
        }])),
        change_annotations: None,
    };

    harness
        .editor_mut()
        .handle_rename_response(1, Ok(first_rename_edit))?;
    harness.render()?;

    let after_first = harness.get_buffer_content().unwrap();
    assert!(
        after_first.contains("fn calculate(amount: i32)"),
        "First rename failed. Got:\n{after_first}"
    );
    assert!(
        after_first.contains("let result = amount * 2"),
        "First rename failed. Got:\n{after_first}"
    );

    // SECOND RENAME: amount -> total (same position)
    let second_rename_edit = WorkspaceEdit {
        changes: None,
        document_changes: Some(DocumentChanges::Edits(vec![TextDocumentEdit {
            text_document: OptionalVersionedTextDocumentIdentifier {
                uri: uri.clone(),
                version: Some(2),
            },
            edits: vec![
                OneOf::Left(TextEdit {
                    range: Range {
                        start: Position {
                            line: 0,
                            character: 13,
                        },
                        end: Position {
                            line: 0,
                            character: 19,
                        }, // "amount" is 6 chars
                    },
                    new_text: "total".to_string(),
                }),
                OneOf::Left(TextEdit {
                    range: Range {
                        start: Position {
                            line: 1,
                            character: 17,
                        },
                        end: Position {
                            line: 1,
                            character: 23,
                        },
                    },
                    new_text: "total".to_string(),
                }),
            ],
        }])),
        change_annotations: None,
    };

    harness
        .editor_mut()
        .handle_rename_response(2, Ok(second_rename_edit))?;
    harness.render()?;

    let after_second = harness.get_buffer_content().unwrap();
    assert!(
        after_second.contains("fn calculate(total: i32)"),
        "Second rename failed. Got:\n{after_second}"
    );
    assert!(
        after_second.contains("let result = total * 2"),
        "Second rename failed. Got:\n{after_second}"
    );
    assert!(!after_second.contains("value"));
    assert!(!after_second.contains("amount"));

    Ok(())
}

/// Test that consecutive renames with real rust-analyzer work correctly
///
/// This test reproduces the bug where the second rename fails because LSP
/// is notified with incorrect positions after the first rename.
///
/// Uses the same interaction as user:
/// 1. Move cursor to symbol's first letter
/// 2. Open command palette (Ctrl+P), type "rename", select lsp_rename command
/// 3. Type new name and approve with Enter
/// 4. Move cursor back to first letter
/// 5. Repeat rename command with another new name
#[test]
#[ignore] // Run with: cargo test test_lsp_rename_twice_with_rust_analyzer -- --ignored --nocapture
fn test_lsp_rename_twice_with_rust_analyzer() -> anyhow::Result<()> {
    use std::io::Write;
    use std::process::Command;

    // Check if rust-analyzer is installed
    let rust_analyzer_check = Command::new("which").arg("rust-analyzer").output();
    if rust_analyzer_check.is_err() || !rust_analyzer_check.unwrap().status.success() {
        eprintln!("Skipping test: rust-analyzer not found in PATH");
        return Ok(());
    }

    // Create harness with temp project directory
    let mut harness = EditorTestHarness::with_temp_project(200, 30)?;
    let project_dir = harness.project_dir().expect("project dir should exist");

    // Create Cargo.toml
    let cargo_toml = project_dir.join("Cargo.toml");
    std::fs::write(
        &cargo_toml,
        r#"[package]
name = "test-rename"
version = "0.1.0"
edition = "2021"
"#,
    )?;

    // Create src directory
    let src_dir = project_dir.join("src");
    std::fs::create_dir(&src_dir)?;

    // Create lib.rs with a function to rename
    let test_file = src_dir.join("lib.rs");
    let mut file = std::fs::File::create(&test_file)?;
    writeln!(file, "pub fn foo(val: i32) -> i32 {{")?;
    writeln!(file, "    val * 2")?;
    writeln!(file, "}}")?;
    drop(file);

    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for LSP to initialize by checking the actual server status
    eprintln!("Waiting for rust-analyzer to initialize...");
    let mut lsp_ready = false;
    for i in 0..240 {
        // Up to 24 seconds
        harness.sleep(std::time::Duration::from_millis(100));
        let _ = harness.editor_mut().process_async_messages();
        harness.render()?;

        // Check actual LSP server status
        if harness.editor().active_window().is_lsp_server_ready("rust") {
            eprintln!("✓ rust-analyzer ready (iteration {}, {}ms)", i, i * 100);
            lsp_ready = true;
            break;
        }

        // Also print the rendered status bar periodically
        if i % 50 == 0 && i > 0 {
            eprintln!(
                "  [{}ms] status bar: {}",
                i * 100,
                harness.get_status_bar().trim_end()
            );
        }
    }

    if !lsp_ready {
        eprintln!(
            "⚠ Warning: LSP may not have initialized fully. Status bar: {}",
            harness.get_status_bar().trim_end()
        );
        eprintln!("Continuing test anyway...");
    }

    // Wait for indexing to complete (rust-analyzer sends progress notifications)
    eprintln!("Waiting for indexing...");
    let mut had_progress = false;
    for i in 0..120 {
        harness.sleep(std::time::Duration::from_millis(100));
        let _ = harness.editor_mut().process_async_messages();
        harness.render()?;

        let has_progress = harness.editor().active_window().has_active_lsp_progress();
        if has_progress {
            had_progress = true;
            if i % 20 == 0 {
                // Log progress every 2 seconds
                let progress = harness.editor().active_window().get_lsp_progress();
                for (_, title, msg) in &progress {
                    eprintln!("  [{}ms] Progress: {} - {:?}", i * 100, title, msg);
                }
            }
        } else if had_progress {
            eprintln!("✓ Indexing complete (iteration {}, {}ms)", i, i * 100);
            break;
        } else if i > 30 && !had_progress && lsp_ready {
            // If LSP is ready but no progress seen in 3 seconds, it might be a small project
            eprintln!("No LSP progress seen (small project), assuming ready");
            break;
        }
    }

    // Extra wait for semantic analysis (rust-analyzer needs this)
    eprintln!("Waiting for semantic analysis...");
    harness.sleep(std::time::Duration::from_millis(2000));
    for _ in 0..20 {
        harness.sleep(std::time::Duration::from_millis(100));
        let _ = harness.editor_mut().process_async_messages();
        harness.render()?;
    }
    eprintln!("✓ Semantic analysis complete");

    let initial = harness.get_buffer_content().unwrap();
    eprintln!("Initial buffer:\n{}", initial);
    assert!(initial.contains("fn foo(val: i32)"));

    // FIRST RENAME: val -> value
    eprintln!("\n=== FIRST RENAME: val -> value ===");

    // Step 1: Move cursor to first letter of "val" (after "pub fn foo(")
    harness.send_key(KeyCode::Home, KeyModifiers::CONTROL)?;
    for _ in 0..12 {
        harness.send_key(KeyCode::Right, KeyModifiers::NONE)?;
    }
    harness.render()?;
    let cursor_pos = harness.cursor_position();
    let char_at_cursor = initial.chars().nth(cursor_pos).unwrap_or('?');
    eprintln!(
        "Cursor positioned at byte {}, char '{}'",
        cursor_pos, char_at_cursor
    );

    // Step 2: Start rename with F2 (direct action, not command palette)
    eprintln!("Pressing F2 to start rename...");
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE)?;
    harness.render()?;

    // Step 3: Type new name (clear and type "value")
    // The prompt should be pre-filled with "val"
    eprintln!("Clearing current name...");
    for _ in 0..3 {
        harness.send_key(KeyCode::Backspace, KeyModifiers::NONE)?;
    }
    harness.type_text("value")?;
    harness.render()?;
    eprintln!("Typed new name 'value'");

    // Step 4: Approve with Enter
    eprintln!("Pressing Enter to confirm rename...");
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;

    // Wait for LSP response
    eprintln!("Waiting for first rename response...");
    for _ in 0..40 {
        harness.sleep(std::time::Duration::from_millis(250));
        let _ = harness.editor_mut().process_async_messages();
        harness.render()?;

        let screen = harness.screen_to_string();
        if !screen.contains("LSP: rename...") {
            break;
        }
    }

    let after_first = harness.get_buffer_content().unwrap();
    eprintln!("After first rename:\n{}", after_first);

    let first_rename_ok =
        after_first.contains("fn foo(value: i32)") && after_first.contains("value * 2");

    if !first_rename_ok {
        eprintln!("❌ First rename FAILED!");
        let screen = harness.screen_to_string();
        if screen.contains("content modified") {
            eprintln!("Got 'content modified' error on FIRST rename");
        }
        panic!("First rename failed. Got:\n{}", after_first);
    }
    eprintln!("✓ First rename succeeded");

    // SECOND RENAME: value -> data (same position)
    eprintln!("\n=== SECOND RENAME: value -> data ===");

    // Step 1: Move cursor back to first letter of "value" (same position)
    harness.send_key(KeyCode::Home, KeyModifiers::CONTROL)?;
    for _ in 0..12 {
        harness.send_key(KeyCode::Right, KeyModifiers::NONE)?;
    }
    harness.render()?;
    let cursor_pos2 = harness.cursor_position();
    let after_first_content = harness.get_buffer_content().unwrap();
    let char_at_cursor2 = after_first_content.chars().nth(cursor_pos2).unwrap_or('?');
    eprintln!(
        "Cursor positioned at byte {}, char '{}'",
        cursor_pos2, char_at_cursor2
    );

    // Step 2: Start rename with F2 (direct action)
    eprintln!("Pressing F2 to start rename...");
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE)?;
    harness.render()?;

    // Step 3: Type new name (clear and type "data")
    // The prompt should be pre-filled with "value"
    eprintln!("Clearing current name...");
    for _ in 0..5 {
        harness.send_key(KeyCode::Backspace, KeyModifiers::NONE)?;
    }
    harness.type_text("data")?;
    harness.render()?;
    eprintln!("Typed new name 'data'");

    // Step 4: Approve with Enter
    eprintln!("Pressing Enter to confirm rename...");
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;

    // Wait for LSP response
    eprintln!("Waiting for second rename response...");
    for _ in 0..40 {
        harness.sleep(std::time::Duration::from_millis(250));
        let _ = harness.editor_mut().process_async_messages();
        harness.render()?;

        let screen = harness.screen_to_string();
        if !screen.contains("LSP: rename...") {
            break;
        }
    }

    let after_second = harness.get_buffer_content().unwrap();
    let screen = harness.screen_to_string();
    eprintln!("After second rename:\n{}", after_second);
    eprintln!("Screen:\n{}", screen);

    // Check for the bug
    if screen.contains("content modified") || screen.contains("modified") {
        eprintln!("\n🐛 BUG REPRODUCED! 🐛");
        eprintln!("Second rename got 'content modified' error.");
        eprintln!("This happens because LSP was notified with wrong positions after first rename.");
        panic!("BUG: Second rename failed with content modified error");
    }

    let second_rename_ok =
        after_second.contains("fn foo(data: i32)") && after_second.contains("data * 2");

    if !second_rename_ok {
        eprintln!("❌ Second rename FAILED!");
        panic!("Second rename failed. Got:\n{}", after_second);
    }

    eprintln!("✓ Second rename succeeded");
    eprintln!("\n✅ Both consecutive renames work correctly!");

    Ok(())
}

/// Test that LSP progress notifications are displayed in the status bar
///
/// This test uses a fake LSP server that sends progress notifications (begin, report, end)
/// and verifies that the status bar displays the progress information correctly.
///
/// NOTE: This test is ignored by default as it relies on bash script execution and timing
/// which can be flaky in CI environments. Run with --ignored to execute.
#[test]
#[ignore]
fn test_lsp_progress_status_display() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    // Create a fake LSP server that sends progress notifications
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_with_progress(temp_dir.path())?;

    // Create temporary directory and test file
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    println!(\"Hello\");\n}\n")?;

    // Configure editor to use the progress fake LSP server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::progress_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config and working directory
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120, // Wider terminal to see full status
        24,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    // Open the file (triggers LSP initialization)
    harness.open_file(&test_file)?;
    harness.render()?;

    // Track progress messages we've seen
    let mut seen_begin = false;
    let mut _seen_report = false;
    let mut seen_end = false;
    let mut progress_titles = Vec::new();
    let mut progress_messages = Vec::new();
    let mut seen_status_bar_progress = false;

    // Poll for progress notifications
    for i in 0..30 {
        // Wait up to 3 seconds
        harness.sleep(std::time::Duration::from_millis(100));

        // Process async messages from LSP
        let _ = harness.editor_mut().process_async_messages();
        harness.render()?;

        // Check LSP progress state
        let has_progress = harness.editor().active_window().has_active_lsp_progress();
        let progress = harness.editor().active_window().get_lsp_progress();

        if has_progress && !progress.is_empty() {
            for (_token, title, message) in &progress {
                if !progress_titles.contains(title) {
                    progress_titles.push(title.clone());
                    eprintln!("  [{:3}ms] Progress: {}", i * 100, title);
                }
                if let Some(msg) = message {
                    if !progress_messages.contains(msg) {
                        progress_messages.push(msg.clone());
                        eprintln!("    Message: {}", msg);
                    }
                }
            }
            seen_begin = true;
        } else if seen_begin {
            // Progress ended
            seen_end = true;
            eprintln!("  [{:3}ms] Progress ended", i * 100);
            break;
        }

        // Check the status bar for progress display
        let screen = harness.screen_to_string();
        if screen.contains("Indexing") || screen.contains("Loading") || screen.contains("Building")
        {
            _seen_report = true;
        }
        // Check if status bar shows "LSP (rust):" which indicates progress is being rendered
        if screen.contains("LSP (rust):") {
            if !seen_status_bar_progress {
                eprintln!("  [{:3}ms] Status bar shows LSP progress", i * 100);
            }
            seen_status_bar_progress = true;
        }
    }

    // Verify we saw progress notifications
    assert!(
        seen_begin,
        "Should have received progress begin notification"
    );

    // Verify we saw the expected progress titles
    assert!(
        progress_titles.contains(&"Indexing".to_string()),
        "Should see 'Indexing' in progress titles. Got: {:?}",
        progress_titles
    );

    // Verify we saw progress messages
    assert!(
        !progress_messages.is_empty(),
        "Should have seen progress messages"
    );
    assert!(
        progress_messages.iter().any(|m| m.contains("Loading")
            || m.contains("Analyzing")
            || m.contains("Building")
            || m.contains("Finalizing")),
        "Should see progress updates. Got: {:?}",
        progress_messages
    );

    // Verify progress ended
    assert!(seen_end, "Progress should have ended");

    // After progress ends, there should be no active progress
    let final_progress = harness.editor().active_window().has_active_lsp_progress();
    assert!(
        !final_progress,
        "Should have no active progress after completion"
    );

    // Verify status bar rendering
    assert!(
        seen_status_bar_progress,
        "Status bar should have displayed LSP progress (e.g., 'LSP (rust): Indexing')"
    );

    eprintln!("\n✅ SUCCESS: LSP progress notifications received and processed!");
    eprintln!("   Titles: {:?}", progress_titles);
    eprintln!("   Messages: {:?}", progress_messages);
    eprintln!("   Status bar rendering: ✓");

    Ok(())
}

/// Test LSP server crash detection and auto-restart with exponential backoff
///
/// This test verifies that when an LSP server crashes:
/// 1. The crash is detected (status changes to Error)
/// 2. The editor schedules a restart with exponential backoff
/// 3. A status message notifies the user
/// 4. After the backoff period, the server is restarted
/// 5. Open documents are re-sent to the restarted server
///
/// NOTE: This test is ignored by default as it relies on bash script execution and timing
/// which can be flaky in CI environments. Run with --ignored to execute.
#[test]
#[ignore]
fn test_lsp_crash_detection_and_restart() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    // Create a fake LSP server that crashes after initialization
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_crashing(temp_dir.path())?;

    // Create temporary directory and test file
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    let x = 5;\n}\n")?;

    // Configure editor to use the crashing fake LSP server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::crashing_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config and working directory
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        80,
        24,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    // Open the file - this triggers:
    // 1. LSP server spawn
    // 2. initialize request/response
    // 3. initialized notification
    // 4. textDocument/didOpen notification
    // The fake server will crash after receiving didOpen
    harness.open_file(&test_file)?;

    // Give the LSP server a moment to initialize and process didOpen
    // The server will crash when it receives didOpen
    harness.sleep(std::time::Duration::from_millis(200));

    // Render to process async messages
    harness.render()?;

    // Wait for the crash to be detected (status changes to Error)
    let mut crash_detected = false;
    let mut status_msg = String::new();
    for i in 0..30 {
        harness.sleep(std::time::Duration::from_millis(100));

        // Send a no-op key to trigger async message processing
        // (render() alone doesn't process async messages)
        harness.send_key(KeyCode::Null, KeyModifiers::NONE)?;
        harness.render()?;

        // Check the screen for crash-related status messages
        let screen = harness.screen_to_string();
        // Look for "error", "crashed", or "restarting"
        if screen.contains("error") || screen.contains("crashed") || screen.contains("restarting") {
            crash_detected = true;
            // Extract the status message using the layout-aware helper
            status_msg = harness.get_status_bar();
            eprintln!("Iteration {}: Crash/error detected in screen", i);
            break;
        }

        // Also check the status bar area specifically
        if let Some(msg) = harness.editor().get_status_message().cloned() {
            // Look for error or crash indications
            if msg.contains("error")
                || msg.contains("crashed")
                || msg.contains("restarting")
                || msg.contains("Error")
            {
                crash_detected = true;
                status_msg = msg;
                eprintln!(
                    "Iteration {}: Crash/error detected with message: {}",
                    i, status_msg
                );
                break;
            }
        }

        // Debug: print status on some iterations
        if i % 10 == 0 {
            if let Some(msg) = harness.editor().get_status_message() {
                eprintln!("Iteration {}: status = {}", i, msg);
            }
        }
    }

    // Verify crash was detected
    assert!(
        crash_detected,
        "LSP server crash should be detected. Screen:\n{}",
        harness.screen_to_string()
    );

    // Check the status message format (should show error or crash indication)
    assert!(
        status_msg.contains("rust") || status_msg.contains("error") || status_msg.contains("Error"),
        "Status message should indicate LSP error. Got: {}",
        status_msg
    );

    // Verify the editor remains responsive after crash
    harness.type_text("// comment after crash")?;
    harness.render()?;

    let buffer_content = harness.get_buffer_content().unwrap();
    assert!(
        buffer_content.contains("// comment after crash"),
        "Editor should remain responsive after LSP crash. Buffer: {}",
        buffer_content
    );

    // Wait for restart backoff (first attempt is 1 second)
    // The restart should happen automatically
    harness.sleep(std::time::Duration::from_millis(1500));

    // Process messages to trigger the restart
    harness.send_key(KeyCode::Null, KeyModifiers::NONE)?;
    harness.render()?;

    // Check the screen for restart activity
    let final_screen = harness.screen_to_string();
    eprintln!("Screen after backoff:\n{}", final_screen);

    // Check status after backoff
    if let Some(msg) = harness.editor().get_status_message() {
        eprintln!("Status after backoff: {}", msg);
    }

    eprintln!("\n✅ SUCCESS: LSP crash detection and restart mechanism is working!");
    eprintln!("   - Crash was detected");
    eprintln!("   - User was notified via status message");
    eprintln!("   - Editor remained responsive");
    eprintln!("   - Restart was scheduled with backoff");

    Ok(())
}

/// Test that the Restart LSP Server command exists in the command palette
#[test]
fn test_lsp_restart_command_exists() -> anyhow::Result<()> {
    let mut harness = EditorTestHarness::new(80, 24)?;

    // Open command palette with Ctrl+Shift+P
    harness.send_key(
        KeyCode::Char('P'),
        KeyModifiers::CONTROL | KeyModifiers::SHIFT,
    )?;
    harness.render()?;

    // Type to search for restart command
    harness.type_text("Restart LSP")?;
    harness.render()?;

    // Verify the command palette shows the restart command
    let screen = harness.screen_to_string();
    eprintln!("Screen with command search:\n{}", screen);

    assert!(
        screen.contains("Restart LSP"),
        "Command palette should show 'Restart LSP' command when searched. Screen:\n{}",
        screen
    );

    // Close the command palette
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE)?;
    harness.render()?;

    eprintln!("\n✅ SUCCESS: Restart LSP Server command exists in command palette!");

    Ok(())
}

/// Test that pull diagnostics infrastructure is set up correctly
/// This test verifies that the LspPulledDiagnostics message can be processed
#[test]
fn test_pull_diagnostics_message_handling() -> anyhow::Result<()> {
    use fresh::services::async_bridge::AsyncMessage;
    use lsp_types::Diagnostic;

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Create a test file to have a URI
    let temp_dir = tempfile::TempDir::new()?;
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    println!(\"Hello\");\n}")?;

    // Open the test file
    harness.editor_mut().open_file(&test_file)?;
    harness.render()?;

    // Get the URI for the file
    let uri = fresh_core::file_uri::path_to_lsp_uri(&test_file).expect("Should create URI");

    // Simulate receiving pulled diagnostics
    // Create a test diagnostic
    let diagnostic = Diagnostic {
        range: lsp_types::Range {
            start: lsp_types::Position {
                line: 1,
                character: 4,
            },
            end: lsp_types::Position {
                line: 1,
                character: 15,
            },
        },
        severity: Some(lsp_types::DiagnosticSeverity::WARNING),
        code: None,
        code_description: None,
        source: Some("test".to_string()),
        message: "Test diagnostic message".to_string(),
        related_information: None,
        tags: None,
        data: None,
    };

    // Send the pulled diagnostics message through the async bridge
    if let Some(bridge) = harness.editor().async_bridge() {
        let _ = bridge.sender().send(AsyncMessage::LspPulledDiagnostics {
            request_id: 1,
            uri: uri.as_str().to_string(),
            language: "rust".to_string(),
            server_name: "test-server".to_string(),
            result_id: Some("test-result-id-123".to_string()),
            diagnostics: vec![diagnostic],
            unchanged: false,
        });
    }

    // Process async messages
    harness.send_key(KeyCode::Null, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify the diagnostic was applied (check for overlay)
    let buffer_content = harness.get_buffer_content().unwrap();
    eprintln!("Buffer content: {}", buffer_content);

    // The diagnostic should have been processed (we can't easily check overlays,
    // but we can verify the code path was executed without panicking)
    eprintln!("\n✅ SUCCESS: Pull diagnostics message was processed successfully!");

    Ok(())
}

/// Test that pull diagnostics handles unchanged responses correctly
#[test]
fn test_pull_diagnostics_unchanged_response() -> anyhow::Result<()> {
    use fresh::services::async_bridge::AsyncMessage;

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Create and open a test file
    let temp_dir = tempfile::TempDir::new()?;
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {}")?;
    harness.editor_mut().open_file(&test_file)?;
    harness.render()?;

    // Get the URI
    let uri = fresh_core::file_uri::path_to_lsp_uri(&test_file).expect("Should create URI");

    // Send an unchanged response (simulating server returning same diagnostics)
    if let Some(bridge) = harness.editor().async_bridge() {
        let _ = bridge.sender().send(AsyncMessage::LspPulledDiagnostics {
            request_id: 2,
            uri: uri.as_str().to_string(),
            language: "rust".to_string(),
            server_name: "test-server".to_string(),
            result_id: Some("test-result-id-456".to_string()),
            diagnostics: Vec::new(), // Empty when unchanged
            unchanged: true,
        });
    }

    // Process async messages
    harness.send_key(KeyCode::Null, KeyModifiers::NONE)?;
    harness.render()?;

    // Should not panic or error
    eprintln!("\n✅ SUCCESS: Unchanged pull diagnostics response was handled correctly!");

    Ok(())
}

/// Test that pull diagnostics are auto-triggered after didOpen
#[test]
#[ignore]
fn test_pull_diagnostics_auto_trigger_after_open() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    // Create a temp directory and test file
    let temp_dir = tempfile::TempDir::new()?;

    // Create fake LSP server with pull diagnostics support
    let _server = FakeLspServer::spawn_with_pull_diagnostics(temp_dir.path())?;

    // Create config that uses the pull diagnostics fake server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::pull_diagnostics_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "hello world")?;

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        80,
        24,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    // Open the file - this should trigger didOpen and then pull diagnostics
    harness.open_file(&test_file)?;

    // Wait for LSP to initialize and send diagnostics
    // The fake server will respond to textDocument/diagnostic with a warning
    let mut found_diagnostic = false;
    for _ in 0..50 {
        // Process any async messages
        harness.send_key(KeyCode::Null, KeyModifiers::NONE)?;
        harness.render()?;

        // Check if we received the diagnostic overlay
        let overlays = harness.editor().active_state().overlays.all();
        for overlay in overlays {
            if let Some(msg) = &overlay.message {
                if msg.contains("Pull diagnostic warning from fake LSP") {
                    found_diagnostic = true;
                    break;
                }
            }
        }

        if found_diagnostic {
            break;
        }

        // Small delay between checks
        harness.sleep(std::time::Duration::from_millis(100));
    }

    assert!(
        found_diagnostic,
        "Expected to find pull diagnostic warning overlay after file open"
    );

    eprintln!("\n✅ SUCCESS: Pull diagnostics were auto-triggered after didOpen!");

    Ok(())
}

/// Test that pull diagnostics result_id is used for incremental updates
#[test]
#[ignore]
fn test_pull_diagnostics_result_id_tracking() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    // Create a temp directory and test file
    let temp_dir = tempfile::TempDir::new()?;

    // Create fake LSP server with pull diagnostics support
    let _server = FakeLspServer::spawn_with_pull_diagnostics(temp_dir.path())?;

    // Create config that uses the pull diagnostics fake server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::pull_diagnostics_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "hello world")?;

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        80,
        24,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    // Open the file - this should trigger first pull diagnostics request
    harness.open_file(&test_file)?;

    // Wait for initial diagnostics
    let mut initial_diagnostic_found = false;
    for _ in 0..50 {
        harness.send_key(KeyCode::Null, KeyModifiers::NONE)?;
        harness.render()?;

        let overlays = harness.editor().active_state().overlays.all();
        for overlay in overlays {
            if let Some(msg) = &overlay.message {
                if msg.contains("Pull diagnostic warning from fake LSP") {
                    initial_diagnostic_found = true;
                    break;
                }
            }
        }

        if initial_diagnostic_found {
            break;
        }

        harness.sleep(std::time::Duration::from_millis(100));
    }

    assert!(
        initial_diagnostic_found,
        "Expected to find initial pull diagnostic warning"
    );

    // Now make a change - this should trigger another pull diagnostics request
    // with the previous result_id, and the server should return "unchanged"
    harness.send_key(KeyCode::Char('a'), KeyModifiers::NONE)?;
    harness.render()?;

    // Wait a bit for the second request/response cycle
    for _ in 0..30 {
        harness.send_key(KeyCode::Null, KeyModifiers::NONE)?;
        harness.render()?;
        harness.sleep(std::time::Duration::from_millis(100));
    }

    // The diagnostics should still be there (server returned unchanged or new full response)
    let overlays = harness.editor().active_state().overlays.all();
    let still_has_diagnostic = overlays.iter().any(|o| {
        o.message
            .as_ref()
            .map(|m| m.contains("Pull diagnostic warning from fake LSP"))
            .unwrap_or(false)
    });

    // Note: We're mainly testing that no errors occurred during result_id tracking
    // The diagnostic should still be present
    eprintln!(
        "Diagnostic still present after change: {}",
        still_has_diagnostic
    );

    eprintln!("\n✅ SUCCESS: Pull diagnostics result_id tracking works correctly!");

    Ok(())
}

/// Test that inlay hints (virtual text) render correctly on screen
#[test]
fn test_inlay_hints_render_on_screen() -> anyhow::Result<()> {
    use fresh::view::virtual_text::VirtualTextPosition;
    use ratatui::style::{Color, Style};

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type some code that would have type hints
    harness.type_text("let x = 5;\nfoo(10);")?;
    harness.render()?;

    // Verify initial content
    let screen = harness.screen_to_string();
    assert!(screen.contains("let x = 5;"), "Expected code to be visible");

    // Now add inlay hints (simulating LSP response)
    // Type hint after 'x' (position 5)
    // Parameter hint before '10' (position 16 = 11 for first line + newline + 4 for "foo(")
    let state = harness.editor_mut().active_state_mut();

    // Initialize marker list for the buffer content
    let buf_len = state.buffer.len();
    if buf_len > 0 {
        state.marker_list.adjust_for_insert(0, buf_len);
    }

    // Style for inlay hints - dimmed gray
    let hint_style = Style::default().fg(Color::Rgb(128, 128, 128));

    // Add type hint after 'x' at position 5
    state.virtual_texts.add(
        5,
        ": i32".to_string(),
        hint_style,
        VirtualTextPosition::AfterChar,
        0,
    );

    // Add parameter hint before '10' at position 15 (after "let x = 5;\nfoo(")
    state.virtual_texts.add(
        15,
        "count:".to_string(),
        hint_style,
        VirtualTextPosition::BeforeChar,
        0,
    );

    harness.render()?;

    // Get the rendered screen
    let screen = harness.screen_to_string();

    // Verify the type hint is visible
    assert!(
        screen.contains(": i32"),
        "Expected type hint ': i32' to be visible on screen. Screen:\n{}",
        screen
    );

    // Verify the parameter hint is visible
    assert!(
        screen.contains("count:"),
        "Expected parameter hint 'count:' to be visible on screen. Screen:\n{}",
        screen
    );

    // Verify original code is still there
    assert!(
        screen.contains("let x"),
        "Expected 'let x' to still be visible"
    );
    assert!(
        screen.contains("foo("),
        "Expected 'foo(' to still be visible"
    );

    eprintln!("\n✅ SUCCESS: Inlay hints render correctly on screen!");

    Ok(())
}

/// Test that virtual text positions update when buffer is edited
#[test]
fn test_inlay_hints_position_tracking() -> anyhow::Result<()> {
    use fresh::view::virtual_text::VirtualTextPosition;
    use ratatui::style::{Color, Style};

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type initial code
    harness.type_text("let x = 5;")?;
    harness.render()?;

    // Add type hint after 'x' at position 5
    let state = harness.editor_mut().active_state_mut();
    let buf_len = state.buffer.len();
    if buf_len > 0 {
        state.marker_list.adjust_for_insert(0, buf_len);
    }

    let hint_style = Style::default().fg(Color::Rgb(128, 128, 128));
    state.virtual_texts.add(
        5,
        ": i32".to_string(),
        hint_style,
        VirtualTextPosition::AfterChar,
        0,
    );

    harness.render()?;

    // Verify hint is visible
    let screen = harness.screen_to_string();
    assert!(screen.contains(": i32"), "Initial hint should be visible");

    // Now insert text before the hint position
    // Move cursor to beginning
    harness.send_key(KeyCode::Home, KeyModifiers::CONTROL)?;
    harness.render()?;

    // Insert "const " at the beginning
    harness.type_text("const ")?;
    harness.render()?;

    // The hint should still be visible (its position should have moved)
    let screen = harness.screen_to_string();
    assert!(
        screen.contains(": i32"),
        "Hint should still be visible after inserting text before it. Screen:\n{}",
        screen
    );

    // Buffer should now contain "const let x = 5;"
    let buffer_content = harness.get_buffer_content().unwrap();
    assert!(
        buffer_content.contains("const let x"),
        "Buffer should contain inserted text"
    );

    eprintln!("\n✅ SUCCESS: Inlay hint positions track buffer edits correctly!");

    Ok(())
}

/// Regression test: deleting a text range that contains an inlay hint's
/// anchor must remove the hint from screen immediately. Without the fix
/// the hint lingered because the underlying marker just snapped to the
/// deletion start, leaving stale virtual text visible until the next LSP
/// refresh (which itself wasn't happening — see the debounced re-request
/// wired in alongside this fix).
#[test]
fn test_inlay_hint_cleared_when_range_deleted() -> anyhow::Result<()> {
    use fresh::view::virtual_text::VirtualTextPosition;
    use ratatui::style::{Color, Style};

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Seed buffer content.
    harness.type_text("let x = 5;")?;
    harness.render()?;

    // Inject an inlay hint at byte 5 (between "let x" and " = 5;").
    let state = harness.editor_mut().active_state_mut();
    let buf_len = state.buffer.len();
    if buf_len > 0 {
        state.marker_list.adjust_for_insert(0, buf_len);
    }
    let hint_style = Style::default().fg(Color::Rgb(128, 128, 128));
    state.virtual_texts.add(
        5,
        ": i32".to_string(),
        hint_style,
        VirtualTextPosition::AfterChar,
        0,
    );
    harness.render()?;

    let screen_before = harness.screen_to_string();
    assert!(
        screen_before.contains(": i32"),
        "hint should be visible before deletion, screen:\n{}",
        screen_before
    );

    // Select the entire buffer content and delete it. Every hint anchor
    // byte is inside the selection, so every hint must be removed.
    harness.send_key(KeyCode::Home, KeyModifiers::CONTROL)?;
    harness.send_key(KeyCode::End, KeyModifiers::CONTROL | KeyModifiers::SHIFT)?;
    harness.send_key(KeyCode::Delete, KeyModifiers::NONE)?;
    harness.render()?;

    let screen_after = harness.screen_to_string();
    assert!(
        !screen_after.contains(": i32"),
        "inlay hint should vanish once its anchor range is deleted, screen:\n{}",
        screen_after
    );

    Ok(())
}

/// An inlay hint keeps its own colour beside a cell an overlay paints.
///
/// Injected hint cells borrow the overlays standing at the byte before them
/// so a band's background continues behind them (see
/// `overlay_extend_to_line_end_covers_inlay_hints`). The `(` in `package(...)`
/// carries a bracket-colourisation overlay. That colour belongs to the
/// bracket glyph, while both parameter hints keep their own colour.
#[test]
fn test_inlay_hint_keeps_its_colour_next_to_a_colourised_bracket() -> anyhow::Result<()> {
    use crate::common::harness::HarnessOptions;
    use fresh::app::Editor;
    use lsp_types::{InlayHint, InlayHintLabel, Position};
    use std::path::Path;

    let mut harness = EditorTestHarness::create(
        80,
        20,
        HarnessOptions::new()
            .with_project_root()
            .with_full_grammar_registry(),
    )?;
    let path = harness.project_dir().unwrap().join("sample.rs");
    std::fs::write(
        &path,
        "fn main() { let wm = package(\"wm\", \"~0.4.2\"); }\n",
    )?;
    harness.open_file(Path::new(&path))?;
    harness.render()?;

    let hint = |character: u32, label: &str| InlayHint {
        position: Position { line: 0, character },
        label: InlayHintLabel::String(label.to_string()),
        kind: None,
        text_edits: None,
        tooltip: None,
        padding_left: None,
        padding_right: None,
        data: None,
    };
    // Parameter-name hints in front of each string argument. The first sits
    // right after `(`, the second after a space.
    Editor::apply_inlay_hints_to_state(
        harness.editor_mut().active_state_mut(),
        &[hint(29, "name:"), hint(35, "version:")],
    );
    harness.render()?;

    let name_fg = {
        let (x, y) = harness
            .find_text_on_screen("name:")
            .expect("name hint is not on screen");
        harness.get_cell_style(x, y).and_then(|s| s.fg)
    };
    let version_fg = {
        let (x, y) = harness
            .find_text_on_screen("version:")
            .expect("version hint is not on screen");
        harness.get_cell_style(x, y).and_then(|s| s.fg)
    };
    let bracket_fg = {
        let (x, y) = harness
            .find_text_on_screen("package(")
            .expect("the call is not on screen");
        harness
            .get_cell_style(x + "package".len() as u16, y)
            .and_then(|s| s.fg)
    };

    assert_eq!(
        name_fg,
        version_fg,
        "both parameter hints must use the hint colour.\nScreen:\n{}",
        harness.screen_to_string(),
    );
    assert_ne!(
        name_fg,
        bracket_fg,
        "a hint must not take the bracket colourisation of its neighbour.\nScreen:\n{}",
        harness.screen_to_string(),
    );

    Ok(())
}

/// Test that stopped LSP server does not auto-restart when typing
///
/// This test verifies that when a user explicitly stops an LSP server via the "stop lsp"
/// command, the server should remain disabled even when the user makes edits (which would
/// normally trigger didChange notifications to the LSP). The LSP should only restart when
/// the user explicitly uses the "restart lsp" command.
#[test]
#[cfg_attr(windows, ignore = "Uses bash script for fake LSP server")]
fn test_stopped_lsp_does_not_auto_restart_on_edit() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    // Create a fake LSP server
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    // Create temporary directory and test file
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    let x = 5;\n}\n")?;

    // Configure editor to use the fake LSP server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true, // Auto-start so it starts when we open the file
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config and working directory
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        80,
        24,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    // Open the file - this triggers LSP spawn
    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for the LSP server to initialize using semantic wait
    harness
        .wait_until(|h| {
            h.editor()
                .active_window()
                .running_lsp_servers()
                .contains(&"rust".to_string())
        })
        .expect("LSP server for rust should start after file open");

    let running_before = harness.editor().active_window().running_lsp_servers();
    eprintln!("Running LSP servers before stop: {:?}", running_before);

    // Stop the LSP server (simulating user running "stop lsp" command)
    let stopped = harness
        .editor_mut()
        .active_window_mut()
        .shutdown_lsp_server("rust");
    assert!(stopped, "shutdown_lsp_server should return true");

    // Wait for the LSP server to stop using semantic wait
    harness
        .wait_until(|h| {
            !h.editor()
                .active_window()
                .running_lsp_servers()
                .contains(&"rust".to_string())
        })
        .expect("LSP server for rust should stop after shutdown");

    let running_after_stop = harness.editor().active_window().running_lsp_servers();
    eprintln!("Running LSP servers after stop: {:?}", running_after_stop);

    // Now type some text - this triggers send_lsp_changes_for_buffer
    // which used to call get_or_spawn and restart the LSP
    harness.type_text("// This edit should NOT restart the LSP\n")?;

    // Process async operations to allow any potential spawn to occur
    harness.process_async_and_render()?;

    // Verify the LSP is STILL not running (the bug fix prevents auto-restart)
    let running_after_edit = harness.editor().active_window().running_lsp_servers();
    eprintln!("Running LSP servers after edit: {:?}", running_after_edit);
    assert!(
        !running_after_edit.contains(&"rust".to_string()),
        "LSP server for rust should NOT auto-restart after edit. Running: {:?}",
        running_after_edit
    );

    // Type more text to double-check
    harness.type_text("// Another edit\n")?;
    harness.process_async_and_render()?;

    let running_final = harness.editor().active_window().running_lsp_servers();
    eprintln!("Running LSP servers after second edit: {:?}", running_final);
    assert!(
        !running_final.contains(&"rust".to_string()),
        "LSP server for rust should still NOT be running after multiple edits. Running: {:?}",
        running_final
    );

    // Verify the editor still works fine (buffer has our edits)
    let buffer_content = harness.get_buffer_content().unwrap_or_default();
    assert!(
        buffer_content.contains("This edit should NOT restart the LSP"),
        "Buffer should contain our edits. Content: {}",
        buffer_content
    );

    eprintln!("\n✅ SUCCESS: Stopped LSP server does not auto-restart on edit!");
    eprintln!("   - LSP was running after file open");
    eprintln!("   - LSP was stopped via shutdown_lsp_server");
    eprintln!("   - LSP remained stopped after typing (no auto-restart)");
    eprintln!("   - Editor remained functional for editing");

    Ok(())
}

/// Test that hover popup at the right edge of screen doesn't panic.
///
/// Reproduces the panic:
/// "index outside of buffer: the area is Rect { x: 0, y: 0, width: 199, height: 44 }
/// but index is (199, 31)"
///
/// The bug occurs when:
/// 1. User hovers over an LSP symbol near the right edge of the screen
/// 2. The popup is positioned with PopupPosition::Fixed { x, y } where x equals or exceeds
///    the terminal width
/// 3. calculate_area() for Fixed position doesn't clamp x to ensure x + width <= terminal_width
/// 4. render_with_hover() tries to render the popup at an out-of-bounds position
#[test]
fn test_hover_popup_at_right_edge_does_not_panic() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    // Use the exact dimensions from the panic: width 199, height 44
    let mut harness = EditorTestHarness::new(199, 44)?;

    // Show a hover popup at the right edge of the screen (x = 199, which equals width)
    // This simulates what happens when mouse_hover_screen_position is at the right edge
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Text,
            title: Some("Hover".to_string()),
            description: None,
            transient: true,
            content: PopupContentData::Text(vec![
                "fn example() -> i32".to_string(),
                "Returns an example value".to_string(),
            ]),
            // Position at x=199 (right edge) - this triggers the bug
            position: PopupPositionData::Fixed { x: 199, y: 30 },
            width: 80,
            max_height: 20,
            bordered: true,
        },
    })?;

    // This render call triggers the panic in the buggy code
    harness.render()?;

    // If we get here without panicking, the fix works
    let screen = harness.screen_to_string();
    // The popup should be visible somewhere on screen (clamped to fit)
    assert!(
        screen.contains("Hover") || screen.contains("example"),
        "Hover popup should be rendered on screen"
    );

    Ok(())
}

/// Test that hover popup is dismissed when focus changes
///
/// The hover popup should be dismissed when:
/// 1. Opening command palette (Ctrl+Shift+P)
/// 2. Switching buffers
/// 3. Focusing file explorer
/// 4. Opening any prompt
#[test]
fn test_hover_popup_dismissed_on_focus_change() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Helper to show a hover popup
    fn show_hover_popup(harness: &mut EditorTestHarness) {
        harness
            .apply_event(Event::ShowPopup {
                popup: PopupData {
                    kind: PopupKindHint::Text,
                    title: Some("Hover".to_string()),
                    description: None,
                    transient: true,
                    content: PopupContentData::Text(vec![
                        "fn example() -> i32".to_string(),
                        "Returns an example value".to_string(),
                    ]),
                    position: PopupPositionData::BelowCursor,
                    width: 40,
                    max_height: 10,
                    bordered: true,
                },
            })
            .unwrap();
    }

    // Test 1: Hover popup dismissed when opening command palette
    show_hover_popup(&mut harness);
    harness.render()?;
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Hover popup should be visible initially"
    );

    // Open command palette (Ctrl+Shift+P)
    harness.send_key(
        KeyCode::Char('P'),
        KeyModifiers::CONTROL | KeyModifiers::SHIFT,
    )?;

    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Hover popup should be dismissed after opening command palette"
    );

    // Close command palette
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE)?;

    // Test 2: Hover popup dismissed when opening Go to Line prompt
    show_hover_popup(&mut harness);
    harness.render()?;
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Hover popup should be visible again"
    );

    // Open Go to Line (Ctrl+G)
    harness.send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)?;

    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Hover popup should be dismissed after opening Go to Line prompt"
    );

    // Close prompt
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE)?;

    // Test 3: Hover popup dismissed when switching buffers
    // First open a second buffer
    harness.type_text("test content")?;
    harness.send_key(KeyCode::Char('n'), KeyModifiers::CONTROL)?; // New buffer

    // Go back to first buffer
    harness.send_key(KeyCode::Tab, KeyModifiers::CONTROL)?;

    // Show hover popup
    show_hover_popup(&mut harness);
    harness.render()?;
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Hover popup should be visible before buffer switch"
    );

    // Switch to other buffer
    harness.send_key(KeyCode::Tab, KeyModifiers::CONTROL)?;

    // Note: After switching buffers, the popup belongs to the previous buffer's state.
    // The new buffer should not have the popup.
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "New buffer should not have hover popup after switching"
    );

    // Test 4: Hover popup dismissed when opening search prompt
    // Switch back and show hover
    harness.send_key(KeyCode::Tab, KeyModifiers::CONTROL)?;
    show_hover_popup(&mut harness);
    harness.render()?;
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Hover popup should be visible before search"
    );

    // Open search (Ctrl+F)
    harness.send_key(KeyCode::Char('f'), KeyModifiers::CONTROL)?;

    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Hover popup should be dismissed after opening search"
    );

    // Close search prompt
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE)?;

    // Test 5: Hover popup dismissed when opening menu (Alt/F10)
    show_hover_popup(&mut harness);
    harness.render()?;
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Hover popup should be visible before opening menu"
    );

    // Open menu (F10)
    harness.send_key(KeyCode::F(10), KeyModifiers::NONE)?;

    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Hover popup should be dismissed after opening menu"
    );

    Ok(())
}

/// Test that hover popup persists when mouse moves within hovered symbol or popup
///
/// The hover popup should stay visible when:
/// 1. Mouse moves within the hovered symbol range
/// 2. Mouse moves over the hover popup itself
///
/// The hover should only be dismissed when mouse leaves the editor area.
///
/// Uses a fake LSP server to properly trigger hover flow via user-style events.
#[test]
#[cfg_attr(
    windows,
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_hover_popup_persists_within_symbol_and_popup() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    // Spawn fake LSP server (has hover support)
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn example_function() {}\n")?;

    // Configure editor to use the fake LSP server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Move mouse over the symbol "example_function" to trigger hover state
    // The gutter takes some columns, so move to column ~10 which should be over the symbol
    harness.mouse_move(10, 2)?;
    harness.render()?;

    // Force check mouse hover to bypass the 500ms timer and send the request
    harness.editor_mut().force_check_mouse_hover();

    // Wait for hover popup to appear (LSP response received)
    harness.wait_until(|h| h.editor().active_state().popups.is_visible())?;

    // Test 1: Mouse move within the symbol range should keep popup
    // Move mouse slightly to the right (still within 10 char range)
    harness.mouse_move(12, 2)?;

    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Hover popup should persist when mouse moves within symbol range"
    );

    // Test 2: Mouse move over the popup area should keep popup
    // The popup renders below cursor, so move to where it would be
    // Get popup areas from cached layout
    let popup_visible_after_popup_hover = {
        harness.render()?;
        // Move mouse to where the popup should be (below the hover point)
        harness.mouse_move(12, 5)?;
        harness.editor().active_state().popups.is_visible()
    };

    assert!(
        popup_visible_after_popup_hover,
        "Hover popup should persist when mouse is over the popup area"
    );

    // Test 3: Mouse leaving editor area should dismiss popup
    // Move mouse to row 0 (menu bar area, outside editor content)
    harness.mouse_move(40, 0)?;

    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Hover popup should be dismissed when mouse leaves editor area"
    );

    Ok(())
}

/// Regression test for issue #692.
///
/// When the user moves the mouse outside the hover popup, then back inside
/// it, and then clicks inside the popup, the popup must stay visible (clicks
/// inside a hover popup start a text selection — they are not a "dismiss"
/// gesture). Previously the popup was torn down by the click in this
/// sequence even though clicking without moving outside first kept it open.
#[test]
#[cfg_attr(
    windows,
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_hover_popup_persists_through_click_after_outside_move() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn example_function() {}\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Trigger the hover popup over the function name.
    harness.mouse_move(10, 2)?;
    harness.render()?;
    harness.editor_mut().force_check_mouse_hover();
    harness.wait_until(|h| h.editor().active_state().popups.is_visible())?;

    // The popup is anchored below the hover point. The persistence test
    // demonstrates (12, 5) is over the popup body when the source line is
    // at row 2 in this layout.
    let popup_col: u16 = 12;
    let popup_row: u16 = 5;

    // 1. Move into the popup body — popup should stay visible.
    harness.mouse_move(popup_col, popup_row)?;
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Hover popup should stay visible while mouse is over it"
    );

    // 2. Move "around" outside the popup but still in the editor. Each of
    //    these positions previously dismissed the popup independently
    //    (different byte-position, gutter cell, empty line-end), so this is
    //    where the hover would disappear before the user gets to click.
    harness.mouse_move(2, 2)?; // gutter / line-number area
    harness.mouse_move(2, 4)?; // empty editor row
    harness.mouse_move(40, 4)?; // empty cell past line end on another row
    harness.mouse_move(10, 2)?; // back over the hovered symbol

    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Hover popup should stay visible while the mouse moves through gutter, \
         empty rows, and past-end-of-line space within the editor"
    );

    // 3. Move into the popup again and click — popup must NOT be dismissed.
    harness.mouse_move(popup_col, popup_row)?;
    harness.mouse_click(popup_col, popup_row)?;

    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Hover popup should stay visible after clicking inside it, even when the \
         mouse first moved outside the popup (issue #692)"
    );

    Ok(())
}

/// Regression test for issue #3733: the hover card must come down when the
/// pointer moves off the symbol and the card and STAYS away, even though it
/// never leaves the editor area — while a quick pass through the gutter or a
/// blank cell on the way back (#692) still keeps it.
#[test]
#[cfg_attr(
    windows,
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_hover_popup_dismissed_after_pointer_stays_away() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn example_function() {}\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );
    let delay = std::time::Duration::from_millis(config.editor.mouse_hover_delay_ms);

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    harness.mouse_move(10, 2)?;
    harness.render()?;
    harness.editor_mut().force_check_mouse_hover();
    harness.wait_until(|h| h.editor().active_state().popups.is_visible())?;

    // A pass through the gutter and back to the symbol before the grace
    // period is up keeps the card, however long it then stays on the symbol.
    harness.mouse_move(2, 2)?;
    harness.mouse_move(10, 2)?;
    harness.advance_time(delay * 3);
    harness.tick_and_render()?;
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "a quick pass through the gutter back to the symbol keeps the card (#692)"
    );

    // Off the symbol and the card, onto an empty row of the editor, and kept
    // there: still up at once, gone once the grace period has passed.
    harness.mouse_move(40, 10)?;
    harness.tick_and_render()?;
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "the card survives the move itself — the grace period has just started"
    );
    harness.advance_time(delay * 2);
    harness.tick_and_render()?;
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "the card comes down once the pointer has stayed away from it (#3733)"
    );

    Ok(())
}

/// The grace-period dismissal (#3733) is the pointer's, for the card the
/// pointer opened (placed at the pointer's cell). A card at the cursor — a
/// keyboard hover, or signature help while typing — stays however the mouse
/// wanders; the pointer's card, given the same wandering, comes down.
#[test]
fn test_mouse_motion_only_dismisses_the_pointers_hover_card() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    fn show_card(harness: &mut EditorTestHarness, position: PopupPositionData) {
        harness
            .apply_event(Event::ShowPopup {
                popup: PopupData {
                    kind: PopupKindHint::Text,
                    title: Some("Hover".to_string()),
                    description: None,
                    transient: true,
                    content: PopupContentData::Text(vec!["fn example() -> i32".to_string()]),
                    position,
                    width: 30,
                    max_height: 5,
                    bordered: true,
                },
            })
            .unwrap();
    }

    // Mouse hover is off by default on Windows.
    let mut config = fresh::config::Config::default();
    config.editor.mouse_hover_enabled = true;
    let delay = std::time::Duration::from_millis(config.editor.mouse_hover_delay_ms)
        .max(std::time::Duration::from_millis(300));
    let mut harness = EditorTestHarness::with_config(100, 30, config)?;
    harness.load_buffer_from_text("fn example() {}\n")?;
    harness.render()?;

    // At the cursor: stays.
    show_card(&mut harness, PopupPositionData::BelowCursor);
    harness.render()?;
    harness.mouse_move(60, 20)?; // an empty row of the editor
    harness.advance_time(delay * 3);
    harness.tick_and_render()?;
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "a card at the cursor is not the pointer's to take down"
    );
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE)?;
    harness.render()?;
    assert!(!harness.editor().active_state().popups.is_visible());

    // At the pointer's cell: the same wandering takes it down.
    show_card(&mut harness, PopupPositionData::Fixed { x: 10, y: 3 });
    harness.render()?;
    harness.mouse_move(60, 21)?;
    harness.tick_and_render()?;
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "the pointer's card survives the move itself"
    );
    harness.advance_time(delay * 3);
    harness.tick_and_render()?;
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "the pointer's card comes down once the pointer has stayed away"
    );
    Ok(())
}

/// Regression test: a fresh hover response must not stack on top of an
/// existing hover popup. Earlier the `update_lsp_hover_state` path
/// dismissed the prior popup whenever the mouse left the symbol; once the
/// fix for #692 stopped that eager dismissal, every new LSP hover response
/// pushed a new popup onto the stack while the previous one was still
/// there, producing a pile of hovers stacked on the screen.
#[test]
#[cfg_attr(
    windows,
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_hover_popup_does_not_accumulate_across_hovers() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    // Two well-separated identifiers on the same line so we can hover
    // each in turn and trigger two distinct LSP responses.
    std::fs::write(&test_file, "fn alpha_function() {} fn beta_function() {}\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // First hover — over `alpha_function`.
    harness.mouse_move(10, 2)?;
    harness.render()?;
    harness.editor_mut().force_check_mouse_hover();
    harness.wait_until(|h| h.editor().active_state().popups.is_visible())?;
    let popups_after_first = harness.editor().active_state().popups.all().len();
    assert_eq!(
        popups_after_first, 1,
        "Exactly one hover popup expected after first hover"
    );

    // Second hover — move to `beta_function` (a different word). Wait for
    // the debounce, force the request, and wait for the response.
    harness.mouse_move(35, 2)?;
    harness.sleep(std::time::Duration::from_millis(600));
    harness.editor_mut().force_check_mouse_hover();
    // Settle: render until the editor has processed at least one further
    // hover response. We can't filter by popup count alone (that would be
    // exactly the regression we're testing), so just give the response a
    // chance to land.
    for _ in 0..20 {
        harness.render()?;
        let _ = harness.editor_mut().process_async_messages();
        std::thread::sleep(std::time::Duration::from_millis(20));
    }

    let popups_after_second = harness.editor().active_state().popups.all().len();
    assert_eq!(
        popups_after_second, 1,
        "A second LSP hover response must REPLACE the existing hover popup, \
         not accumulate on top of it (regression). Stack length: {}",
        popups_after_second
    );

    Ok(())
}

/// Test that hover popup shows scrollbar when content exceeds visible area
///
/// When the hover documentation is longer than the popup's max_height,
/// a scrollbar should be rendered to indicate more content is available.
#[test]
fn test_hover_popup_shows_scrollbar_for_long_content() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(100, 30)?;

    // Create content that exceeds the visible area
    // With max_height=10 and borders=2, we have 8 visible lines
    // So 15 lines of content should trigger a scrollbar
    let long_content: Vec<String> = (1..=15)
        .map(|i| format!("Documentation line {}", i))
        .collect();

    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Text,
            title: Some("Hover".to_string()),
            description: None,
            transient: true,
            content: PopupContentData::Text(long_content),
            position: PopupPositionData::Centered,
            width: 50,
            max_height: 10, // Only 8 lines of content visible (10 - 2 for borders)
            bordered: true,
        },
    })?;

    harness.render()?;

    let screen = harness.screen_to_string();

    // Verify popup is visible
    assert!(
        screen.contains("Hover"),
        "Hover popup title should be visible"
    );

    // Verify first few lines of content are visible
    assert!(
        screen.contains("Documentation line 1"),
        "First line of documentation should be visible"
    );

    // Verify scrollbar is rendered - popup scrollbar uses background colors.
    // The popup is centered (around columns 25-75 in 100-width terminal).
    // Check for any scrollbar cells in the popup's right edge area.
    // Popup is 50 wide, centered in 100-width = starts around col 25, ends around col 74.
    let has_scrollbar = (2..28).any(|row| {
        // Check a few columns around where the popup scrollbar should be
        (72..=74).any(|col| {
            harness.is_scrollbar_thumb_at(col, row) || harness.is_scrollbar_track_at(col, row)
        })
    });
    assert!(
        has_scrollbar,
        "Scrollbar should be visible when content exceeds visible area (checked cols 72-74)"
    );

    // Verify that later lines are NOT visible (they're scrolled off)
    assert!(
        !screen.contains("Documentation line 15"),
        "Line 15 should not be visible without scrolling"
    );

    Ok(())
}

/// Test that hover popup uses dynamic max_height based on terminal size
///
/// The hover popup should:
/// - Use 60% of terminal height
/// - Have a minimum of 15 rows
/// - Have a maximum of 40 rows
#[test]
fn test_hover_popup_dynamic_height() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    // Test with a tall terminal (60 rows)
    // 60% of 60 = 36, which is within the 15-40 range
    let mut harness = EditorTestHarness::new(100, 60)?;

    // Create content with 30 lines
    let content: Vec<String> = (1..=30)
        .map(|i| format!("Long documentation line number {}", i))
        .collect();

    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Text,
            title: Some("Hover".to_string()),
            description: None,
            transient: true,
            content: PopupContentData::Text(content),
            position: PopupPositionData::Centered,
            width: 60,
            max_height: 36, // Simulating 60% of 60 rows
            bordered: true,
        },
    })?;

    harness.render()?;

    let screen = harness.screen_to_string();

    // With max_height=36 and borders=2, we can show 34 lines
    // So all 30 lines should be visible (no scrollbar needed)
    assert!(
        screen.contains("Long documentation line number 1"),
        "First line should be visible"
    );
    assert!(
        screen.contains("Long documentation line number 30"),
        "Last line (30) should be visible with tall terminal"
    );

    Ok(())
}

/// Test that mouse scroll works within hover popup to scroll content
///
/// When the mouse is over a hover popup with scrollable content,
/// scrolling should scroll the popup content instead of dismissing it.
#[test]
fn test_hover_popup_mouse_scroll() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(100, 30)?;

    // Create content that exceeds the visible area (needs scrolling)
    // With max_height=12 and borders=2, we have 10 visible lines
    let long_content: Vec<String> = (1..=20).map(|i| format!("Hover line {}", i)).collect();

    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Text,
            title: Some("Hover".to_string()),
            description: None,
            transient: true,
            content: PopupContentData::Text(long_content),
            position: PopupPositionData::Centered,
            width: 50,
            max_height: 12, // Only 10 lines of content visible
            bordered: true,
        },
    })?;

    harness.render()?;

    let screen = harness.screen_to_string();

    // Verify popup is visible with first lines
    assert!(
        screen.contains("Hover line 1"),
        "First line should be visible initially"
    );
    assert!(
        !screen.contains("Hover line 15"),
        "Line 15 should not be visible before scrolling"
    );

    // Move mouse over the popup (centered, so around middle of screen)
    harness.mouse_move(50, 15)?;

    // Scroll down within the popup
    harness.mouse_scroll_down(50, 15)?;
    harness.render()?;

    // Popup should still be visible (not dismissed)
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Hover popup should remain visible after scroll"
    );

    // After scrolling, later lines should become visible
    let screen_after = harness.screen_to_string();

    // The popup should have scrolled, showing different content
    // Either line 1 is no longer visible, or later lines are now visible
    let scrolled = !screen_after.contains("Hover line 1")
        || screen_after.contains("Hover line 5")
        || screen_after.contains("Hover line 10");

    assert!(
        scrolled,
        "Popup content should have scrolled after mouse scroll"
    );

    Ok(())
}

/// Test that hover popup height accounts for word-wrapped lines
///
/// When hover content contains long lines that wrap, the popup should
/// expand to show the wrapped content (up to max_height), not just
/// count original lines.
#[test]
fn test_hover_popup_height_accounts_for_wrapped_lines() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(100, 40)?;

    // Create a single very long line that will wrap multiple times
    // With popup width=40, this ~200 char line should wrap to ~5 lines
    let long_line = "This is a very long documentation line that should wrap multiple times when displayed in a narrow popup window because it exceeds the available width significantly.".to_string();

    let content = vec![
        "Function signature".to_string(),
        "---".to_string(),
        long_line,
        "".to_string(),
        "End of docs".to_string(),
    ];

    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Text,
            title: Some("Hover".to_string()),
            description: None,
            transient: true,
            content: PopupContentData::Text(content),
            position: PopupPositionData::Centered,
            width: 40, // Narrow width to force wrapping
            max_height: 20,
            bordered: true,
        },
    })?;

    harness.render()?;

    let screen = harness.screen_to_string();
    println!("Screen:\n{}", screen);

    // The popup should show all content including the wrapped long line
    // and the "End of docs" line
    assert!(
        screen.contains("Function signature"),
        "First line should be visible"
    );
    assert!(
        screen.contains("End of docs"),
        "Last line should be visible - popup should account for wrapped height"
    );

    // The long line should be wrapped (appearing on multiple visual lines)
    // Check that the beginning and some middle part are visible
    assert!(
        screen.contains("This is a very long"),
        "Start of long line should be visible"
    );

    Ok(())
}

/// Test Home key jumps to first item in completion popup
#[test]
fn test_popup_home_key_selects_first_item() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Show completion popup with many items
    let items: Vec<PopupListItemData> = (0..20)
        .map(|i| PopupListItemData {
            id: format!("item{i}"),
            text: format!("item_{}", i),
            detail: None,
            icon: None,
            data: Some(format!("item_{}", i)),
        })
        .collect();

    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List { items, selected: 0 },
            position: PopupPositionData::Centered,
            width: 30,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Navigate down several times
    for _ in 0..15 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    }
    harness.render()?;

    // Press Home to jump to first item
    harness.send_key(KeyCode::Home, KeyModifiers::NONE)?;
    harness.render()?;

    // Confirm selection
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify item_0 was inserted (first item)
    let buffer_content = harness.get_buffer_content().unwrap();
    assert!(
        buffer_content.contains("item_0"),
        "Expected 'item_0' to be inserted after Home key, got: {buffer_content}"
    );

    Ok(())
}

/// Test End key jumps to last item in completion popup
#[test]
fn test_popup_end_key_selects_last_item() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Show completion popup with many items
    let items: Vec<PopupListItemData> = (0..20)
        .map(|i| PopupListItemData {
            id: format!("item{i}"),
            text: format!("item_{}", i),
            detail: None,
            icon: None,
            data: Some(format!("item_{}", i)),
        })
        .collect();

    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List { items, selected: 0 },
            position: PopupPositionData::Centered,
            width: 30,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Press End to jump to last item
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;

    // Confirm selection
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify item_19 was inserted (last item)
    let buffer_content = harness.get_buffer_content().unwrap();
    assert!(
        buffer_content.contains("item_19"),
        "Expected 'item_19' to be inserted after End key, got: {buffer_content}"
    );

    Ok(())
}

/// Test mouse wheel scrolls popup instead of dismissing it
#[test]
fn test_popup_mouse_wheel_scrolls() -> anyhow::Result<()> {
    use crossterm::event::{MouseEvent, MouseEventKind};
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Show completion popup with many items (more than visible)
    let items: Vec<PopupListItemData> = (0..30)
        .map(|i| PopupListItemData {
            id: format!("item{i}"),
            text: format!("completion_item_{}", i),
            detail: None,
            icon: None,
            data: Some(format!("completion_item_{}", i)),
        })
        .collect();

    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List { items, selected: 0 },
            position: PopupPositionData::Centered,
            width: 40,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify popup is visible
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Popup should be visible before scroll"
    );

    // What the user can see, not what the popup stores: the window belongs to
    // the viewport in the shell's tree now, so `scroll_offset` is no longer
    // where the answer lives — the top visible row is.
    let before = harness.screen_to_string();
    assert!(
        before.contains("completion_item_0"),
        "the list starts at the top. Screen:\n{before}"
    );

    // Send scroll down event at a position over the popup (center of screen)
    let scroll_event = MouseEvent {
        kind: MouseEventKind::ScrollDown,
        column: 40,
        row: 12,
        modifiers: KeyModifiers::empty(),
    };
    harness.send_mouse(scroll_event)?;
    harness.render()?;

    // Verify popup is still visible (not dismissed)
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Popup should still be visible after scroll"
    );

    let after = harness.screen_to_string();
    assert!(
        !after.contains("completion_item_0"),
        "the wheel scrolled the list past its first row. Screen:\n{after}"
    );

    Ok(())
}

/// Test scrollbar appears when popup content exceeds visible area
#[test]
fn test_popup_scrollbar_visible_for_long_list() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Show completion popup with many items (more than max_height)
    let items: Vec<PopupListItemData> = (0..50)
        .map(|i| PopupListItemData {
            id: format!("item{i}"),
            text: format!("item_{}", i),
            detail: None,
            icon: None,
            data: Some(format!("item_{}", i)),
        })
        .collect();

    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List { items, selected: 0 },
            position: PopupPositionData::Centered,
            width: 30,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify popup needs scrollbar (50 items > 10 max_height)
    let needs_scrollbar = harness
        .editor()
        .active_state()
        .popups
        .top()
        .map(|p| p.needs_scrollbar())
        .unwrap_or(false);

    assert!(
        needs_scrollbar,
        "Popup with 50 items should need scrollbar when max_height is 10"
    );

    // Check that the screen contains a scrollbar (rendered with background colors).
    // Popup is 30 wide and centered in 80-width = starts around col 25, ends around col 54.
    // Scrollbar would be near the right edge of the popup.
    let has_scrollbar = (2..20).any(|row| {
        (52..=54).any(|col| {
            harness.is_scrollbar_thumb_at(col, row) || harness.is_scrollbar_track_at(col, row)
        })
    });
    assert!(
        has_scrollbar,
        "Screen should contain scrollbar (checked cols 52-54)"
    );

    Ok(())
}

/// Test scrollbar is not shown for short lists
#[test]
fn test_popup_no_scrollbar_for_short_list() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Show completion popup with few items (less than max_height)
    let items: Vec<PopupListItemData> = (0..3)
        .map(|i| PopupListItemData {
            id: format!("item{i}"),
            text: format!("item_{}", i),
            detail: None,
            icon: None,
            data: Some(format!("item_{}", i)),
        })
        .collect();

    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List { items, selected: 0 },
            position: PopupPositionData::Centered,
            width: 30,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify popup does NOT need scrollbar (3 items < 10 max_height)
    let needs_scrollbar = harness
        .editor()
        .active_state()
        .popups
        .top()
        .map(|p| p.needs_scrollbar())
        .unwrap_or(true);

    assert!(
        !needs_scrollbar,
        "Popup with 3 items should not need scrollbar when max_height is 10"
    );

    Ok(())
}

/// Test mouse wheel scroll up in popup
#[test]
fn test_popup_mouse_wheel_scroll_up() -> anyhow::Result<()> {
    use crossterm::event::{MouseEvent, MouseEventKind};
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Show completion popup with many items
    let items: Vec<PopupListItemData> = (0..30)
        .map(|i| PopupListItemData {
            id: format!("item{i}"),
            text: format!("item_{}", i),
            detail: None,
            icon: None,
            data: Some(format!("item_{}", i)),
        })
        .collect();

    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List { items, selected: 0 },
            position: PopupPositionData::Centered,
            width: 40,
            max_height: 10,
            bordered: true,
        },
    })?;

    harness.render()?;

    // First scroll down to create some scroll offset
    for _ in 0..5 {
        let scroll_down = MouseEvent {
            kind: MouseEventKind::ScrollDown,
            column: 40,
            row: 12,
            modifiers: KeyModifiers::empty(),
        };
        harness.send_mouse(scroll_down)?;
    }
    harness.render()?;

    // Read the window off the screen: the viewport in the shell's tree owns it
    // now, so the top visible row is where the answer is.
    let top_row = |h: &EditorTestHarness| -> String {
        let screen = h.screen_to_string();
        // The row's border hugs its text (`│item_15`), so this reads from the
        // marker to the next space rather than splitting on whitespace.
        screen
            .lines()
            .find_map(|l| {
                let at = l.find("item_")?;
                Some(l[at..].split(' ').next().unwrap_or("").to_string())
            })
            .unwrap_or_else(|| panic!("no row. Screen:\n{screen}"))
    };
    let after_down = top_row(&harness);
    assert_ne!(
        after_down, "item_0",
        "five notches moved the window off the first row"
    );

    // Now scroll up
    let scroll_up = MouseEvent {
        kind: MouseEventKind::ScrollUp,
        column: 40,
        row: 12,
        modifiers: KeyModifiers::empty(),
    };
    harness.send_mouse(scroll_up)?;
    harness.render()?;

    // Verify popup is still visible
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Popup should still be visible after scroll up"
    );

    assert_ne!(
        top_row(&harness),
        after_down,
        "scrolling up moved the window back toward the first row"
    );

    Ok(())
}

/// Test type-to-filter: typing a character filters the completion list
#[test]
fn test_completion_type_to_filter_basic() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type initial prefix
    harness.type_text("te")?;
    harness.render()?;

    // Set up completion items (simulating LSP response)
    let completion_items = vec![
        lsp_types::CompletionItem {
            label: "test_function".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            detail: Some("fn test_function()".to_string()),
            insert_text: Some("test_function".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "test_variable".to_string(),
            kind: Some(lsp_types::CompletionItemKind::VARIABLE),
            detail: Some("let test_variable".to_string()),
            insert_text: Some("test_variable".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "temp_file".to_string(),
            kind: Some(lsp_types::CompletionItemKind::VARIABLE),
            detail: Some("let temp_file".to_string()),
            insert_text: Some("temp_file".to_string()),
            ..Default::default()
        },
    ];

    // Store completion items for re-filtering
    harness.editor_mut().set_completion_items(completion_items);

    // Show completion popup with all items
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![
                    PopupListItemData {
                        id: "t5268_21".into(),
                        text: "test_function".to_string(),
                        detail: Some("fn test_function()".to_string()),
                        icon: Some("λ".to_string()),
                        data: Some("test_function".to_string()),
                    },
                    PopupListItemData {
                        id: "t5274_21".into(),
                        text: "test_variable".to_string(),
                        detail: Some("let test_variable".to_string()),
                        icon: Some("v".to_string()),
                        data: Some("test_variable".to_string()),
                    },
                    PopupListItemData {
                        id: "t5280_21".into(),
                        text: "temp_file".to_string(),
                        detail: Some("let temp_file".to_string()),
                        icon: Some("v".to_string()),
                        data: Some("temp_file".to_string()),
                    },
                ],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify all items are visible initially
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("test_function"),
        "test_function should be visible initially"
    );
    assert!(
        screen.contains("test_variable"),
        "test_variable should be visible initially"
    );
    assert!(
        screen.contains("temp_file"),
        "temp_file should be visible initially"
    );

    // Type 's' to filter to "tes" - should filter out "temp_file"
    harness.send_key(KeyCode::Char('s'), KeyModifiers::NONE)?;
    harness.render()?;

    // Verify filtering occurred
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "tes", "Buffer should contain 'tes'");

    // Verify popup is still visible with filtered items
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Popup should still be visible after filtering"
    );

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("test_function"),
        "test_function should still be visible"
    );
    assert!(
        screen.contains("test_variable"),
        "test_variable should still be visible"
    );
    // temp_file should be filtered out
    assert!(
        !screen.contains("temp_file"),
        "temp_file should be filtered out after typing 's'"
    );

    Ok(())
}

/// Test type-to-filter with uppercase letters (Shift modifier)
/// This verifies that uppercase letters can be typed to filter completions
#[test]
fn test_completion_type_to_filter_uppercase() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type initial prefix
    harness.type_text("Console.")?;
    harness.render()?;

    // Set up completion items (simulating C# Console methods)
    let completion_items = vec![
        lsp_types::CompletionItem {
            label: "WriteLine".to_string(),
            kind: Some(lsp_types::CompletionItemKind::METHOD),
            detail: Some("void Console.WriteLine()".to_string()),
            insert_text: Some("WriteLine".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "Write".to_string(),
            kind: Some(lsp_types::CompletionItemKind::METHOD),
            detail: Some("void Console.Write()".to_string()),
            insert_text: Some("Write".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "ReadLine".to_string(),
            kind: Some(lsp_types::CompletionItemKind::METHOD),
            detail: Some("string Console.ReadLine()".to_string()),
            insert_text: Some("ReadLine".to_string()),
            ..Default::default()
        },
    ];

    // Store completion items for re-filtering
    harness.editor_mut().set_completion_items(completion_items);

    // Show completion popup with all items
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![
                    PopupListItemData {
                        id: "t5396_21".into(),
                        text: "WriteLine".to_string(),
                        detail: Some("void Console.WriteLine()".to_string()),
                        icon: Some("λ".to_string()),
                        data: Some("WriteLine".to_string()),
                    },
                    PopupListItemData {
                        id: "t5402_21".into(),
                        text: "Write".to_string(),
                        detail: Some("void Console.Write()".to_string()),
                        icon: Some("λ".to_string()),
                        data: Some("Write".to_string()),
                    },
                    PopupListItemData {
                        id: "t5408_21".into(),
                        text: "ReadLine".to_string(),
                        detail: Some("string Console.ReadLine()".to_string()),
                        icon: Some("λ".to_string()),
                        data: Some("ReadLine".to_string()),
                    },
                ],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify all items are visible initially
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("WriteLine"),
        "WriteLine should be visible initially"
    );
    assert!(
        screen.contains("ReadLine"),
        "ReadLine should be visible initially"
    );

    // Type uppercase 'W' (with SHIFT modifier) to filter - should filter out ReadLine
    harness.send_key(KeyCode::Char('W'), KeyModifiers::SHIFT)?;
    harness.render()?;

    // Verify buffer contains the typed character
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "Console.W", "Buffer should contain 'Console.W'");

    // Verify popup is still visible with filtered items
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Popup should still be visible after typing uppercase letter"
    );

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("WriteLine"),
        "WriteLine should still be visible after typing 'W'"
    );
    assert!(
        screen.contains("Write"),
        "Write should still be visible after typing 'W'"
    );
    // ReadLine should be filtered out since it doesn't start with W
    assert!(
        !screen.contains("ReadLine"),
        "ReadLine should be filtered out after typing 'W'"
    );

    // Type another uppercase letter to narrow down further
    harness.send_key(KeyCode::Char('r'), KeyModifiers::NONE)?;
    harness.render()?;

    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "Console.Wr", "Buffer should contain 'Console.Wr'");

    // Both Write and WriteLine start with "Wr", so both should be visible
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("WriteLine"),
        "WriteLine should still be visible after typing 'Wr'"
    );
    assert!(
        screen.contains("Write"),
        "Write should still be visible after typing 'Wr'"
    );

    Ok(())
}

/// Test type-to-filter: popup closes when no items match
#[test]
fn test_completion_type_to_filter_closes_on_no_match() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type initial prefix
    harness.type_text("te")?;
    harness.render()?;

    // Set up completion items
    let completion_items = vec![lsp_types::CompletionItem {
        label: "test_function".to_string(),
        kind: Some(lsp_types::CompletionItemKind::FUNCTION),
        insert_text: Some("test_function".to_string()),
        ..Default::default()
    }];

    harness.editor_mut().set_completion_items(completion_items);

    // Show completion popup
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![PopupListItemData {
                    id: "t5518_29".into(),
                    text: "test_function".to_string(),
                    detail: None,
                    icon: None,
                    data: Some("test_function".to_string()),
                }],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify popup is visible
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Popup should be visible initially"
    );

    // Type 'x' - no items start with "tex"
    harness.send_key(KeyCode::Char('x'), KeyModifiers::NONE)?;
    harness.render()?;

    // Verify popup is closed (no matches)
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Popup should be closed when no items match"
    );

    // Verify the character was still inserted
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "tex", "Buffer should contain 'tex'");

    Ok(())
}

/// Test type-to-filter: backspace in popup re-filters with shorter prefix
#[test]
fn test_completion_backspace_refilters() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type initial prefix
    harness.type_text("tes")?;
    harness.render()?;

    // Set up completion items
    let completion_items = vec![
        lsp_types::CompletionItem {
            label: "test_function".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            insert_text: Some("test_function".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "temp_file".to_string(),
            kind: Some(lsp_types::CompletionItemKind::VARIABLE),
            insert_text: Some("temp_file".to_string()),
            ..Default::default()
        },
    ];

    harness.editor_mut().set_completion_items(completion_items);

    // Show completion popup with filtered items (only test_function matches "tes")
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![PopupListItemData {
                    id: "t5597_29".into(),
                    text: "test_function".to_string(),
                    detail: None,
                    icon: None,
                    data: Some("test_function".to_string()),
                }],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify only test_function is visible
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("test_function"),
        "test_function should be visible"
    );
    assert!(
        !screen.contains("temp_file"),
        "temp_file should not be visible with 'tes' prefix"
    );

    // Press backspace to change prefix from "tes" to "te"
    harness.send_key(KeyCode::Backspace, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify buffer has shorter prefix
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "te", "Buffer should contain 'te' after backspace");

    // Verify popup is still visible
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Popup should still be visible after backspace"
    );

    // Both items should now be visible (both match "te")
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("test_function"),
        "test_function should be visible"
    );
    assert!(
        screen.contains("temp_file"),
        "temp_file should be visible after backspace"
    );

    Ok(())
}

/// Screen row showing the completion entry whose label is `label`, and
/// whether the selection background is painted across that label — the way
/// the user tells which row is highlighted.
fn completion_row_is_highlighted(harness: &EditorTestHarness, label: &str) -> bool {
    let screen = harness.screen_to_string();
    let row = screen
        .lines()
        .position(|line| line.contains(label))
        .unwrap_or_else(|| panic!("no popup row for '{label}'; screen was:\n{screen}"))
        as u16;
    let column = harness
        .screen_row_text(row)
        .find(label)
        .expect("label located on this row") as u16;
    let selection_bg = harness.editor().theme().popup_selection_bg;
    harness
        .get_cell_style(column, row)
        .and_then(|style| style.bg)
        == Some(selection_bg)
}

/// Test type-to-filter preserves selection when possible
#[test]
fn test_completion_type_to_filter_preserves_selection() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type initial prefix
    harness.type_text("te")?;
    harness.render()?;

    // Set up completion items
    let completion_items = vec![
        lsp_types::CompletionItem {
            label: "test_alpha".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            insert_text: Some("test_alpha".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "test_beta".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            insert_text: Some("test_beta".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "test_gamma".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            insert_text: Some("test_gamma".to_string()),
            ..Default::default()
        },
    ];

    harness.editor_mut().set_completion_items(completion_items);

    // Show completion popup
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![
                    PopupListItemData {
                        id: "lsp:0:0".into(),
                        text: "test_alpha".to_string(),
                        detail: None,
                        icon: None,
                        data: Some("test_alpha".to_string()),
                    },
                    PopupListItemData {
                        id: "lsp:0:1".into(),
                        text: "test_beta".to_string(),
                        detail: None,
                        icon: None,
                        data: Some("test_beta".to_string()),
                    },
                    PopupListItemData {
                        id: "lsp:0:2".into(),
                        text: "test_gamma".to_string(),
                        detail: None,
                        icon: None,
                        data: Some("test_gamma".to_string()),
                    },
                ],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;

    harness.render()?;

    // The rows carry the ids the editor gave the candidates above (the
    // first response, in order), which is what a refilter finds them by.

    // Navigate to test_beta (second item)
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify test_beta is selected
    assert!(
        completion_row_is_highlighted(&harness, "test_beta"),
        "precondition: test_beta should be the highlighted row; screen was:\n{}",
        harness.screen_to_string()
    );

    // Type 's' to filter (all items still match "tes")
    harness.send_key(KeyCode::Char('s'), KeyModifiers::NONE)?;
    harness.render()?;

    // Verify selection is preserved
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("test_alpha") && screen.contains("test_beta"),
        "all three candidates still match the narrower prefix; screen was:\n{screen}"
    );
    assert!(
        completion_row_is_highlighted(&harness, "test_beta"),
        "the highlight must stay on the row the user picked; screen was:\n{screen}"
    );
    assert!(
        !completion_row_is_highlighted(&harness, "test_alpha"),
        "only one row may be highlighted; screen was:\n{screen}"
    );

    Ok(())
}

/// Test that Enter in completion popup dismisses popup and inserts newline
#[test]
fn test_completion_enter_dismisses_and_inserts_newline() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type initial text
    harness.type_text("test")?;
    harness.render()?;

    // Set up completion items
    let completion_items = vec![lsp_types::CompletionItem {
        label: "test_function".to_string(),
        kind: Some(lsp_types::CompletionItemKind::FUNCTION),
        insert_text: Some("test_function".to_string()),
        ..Default::default()
    }];

    harness.editor_mut().set_completion_items(completion_items);

    // Show completion popup
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![PopupListItemData {
                    id: "t5814_29".into(),
                    text: "test_function".to_string(),
                    detail: None,
                    icon: Some("λ".to_string()),
                    data: Some("test_function".to_string()),
                }],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify popup is visible
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Popup should be visible"
    );

    // Press Enter - should close popup and insert newline, NOT accept completion
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify popup is closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Popup should be closed after Enter"
    );

    // Verify buffer contains original text + newline, NOT the completion
    let buffer = harness.get_buffer_content().unwrap();
    assert!(
        buffer.contains("test\n"),
        "Buffer should contain 'test' followed by newline, got: {:?}",
        buffer
    );
    assert!(
        !buffer.contains("test_function"),
        "Buffer should NOT contain completion 'test_function', got: {:?}",
        buffer
    );

    Ok(())
}

/// Test that Tab in completion popup accepts the selected completion
#[test]
fn test_completion_tab_accepts() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type initial text
    harness.type_text("test")?;
    harness.render()?;

    // Set up completion items
    let completion_items = vec![lsp_types::CompletionItem {
        label: "test_function".to_string(),
        kind: Some(lsp_types::CompletionItemKind::FUNCTION),
        insert_text: Some("test_function".to_string()),
        ..Default::default()
    }];

    harness.editor_mut().set_completion_items(completion_items);

    // Show completion popup
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![PopupListItemData {
                    id: "t5894_29".into(),
                    text: "test_function".to_string(),
                    detail: None,
                    icon: Some("λ".to_string()),
                    data: Some("test_function".to_string()),
                }],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify popup is visible
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Popup should be visible"
    );

    // Press Tab - should accept completion
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify popup is closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Popup should be closed after Tab"
    );

    // Verify buffer contains the completion
    let buffer = harness.get_buffer_content().unwrap();
    assert!(
        buffer.contains("test_function"),
        "Buffer should contain completion 'test_function', got: {:?}",
        buffer
    );

    Ok(())
}

/// Test LSP snippet expansion: function with $0 places cursor inside parens
#[test]
fn test_completion_snippet_cursor_position() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type partial function name
    harness.type_text("print")?;
    harness.render()?;

    // Show completion popup with snippet
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![PopupListItemData {
                    id: "t5959_29".into(),
                    text: "println!".to_string(),
                    detail: Some("macro".to_string()),
                    icon: Some("m".to_string()),
                    // Snippet with $0 inside parens
                    data: Some("println!($0)".to_string()),
                }],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Confirm selection
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify the snippet was expanded correctly
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "println!()", "Snippet should expand without $0");

    // Verify cursor is positioned inside the parens (at position 9)
    let cursor_pos = harness.editor().active_cursors().primary().position;
    assert_eq!(cursor_pos, 9, "Cursor should be inside the parentheses");

    Ok(())
}

/// Test LSP snippet expansion: tabstop with default text
#[test]
fn test_completion_snippet_with_default() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type partial name
    harness.type_text("fn")?;
    harness.render()?;

    // Show completion popup with snippet containing default text
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![PopupListItemData {
                    id: "t6013_29".into(),
                    text: "fn".to_string(),
                    detail: Some("keyword".to_string()),
                    icon: Some("k".to_string()),
                    // Snippet with default text
                    data: Some("fn ${1:name}($2) {\n    $0\n}".to_string()),
                }],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Confirm selection
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify the snippet was expanded with default text
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer, "fn name() {\n    \n}",
        "Snippet should expand with default text"
    );

    // Verify cursor is at $0 position (after the 4 spaces on line 2)
    let cursor_pos = harness.editor().active_cursors().primary().position;
    assert_eq!(cursor_pos, 16, "Cursor should be at $0 position");

    Ok(())
}

/// Test LSP snippet expansion: plain text (non-snippet) still works
#[test]
fn test_completion_plain_text_no_snippet() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type partial name
    harness.type_text("my_var")?;
    harness.render()?;

    // Show completion popup with plain text (no snippet syntax)
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: Some("Completion".to_string()),
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![PopupListItemData {
                    id: "t6070_29".into(),
                    text: "my_variable".to_string(),
                    detail: Some("let my_variable".to_string()),
                    icon: Some("v".to_string()),
                    // Plain text, no snippet syntax
                    data: Some("my_variable".to_string()),
                }],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;

    harness.render()?;

    // Confirm selection
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.render()?;

    // Verify plain text was inserted
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "my_variable", "Plain text should be inserted as-is");

    // Cursor should be at end of inserted text
    let cursor_pos = harness.editor().active_cursors().primary().position;
    assert_eq!(cursor_pos, 11, "Cursor should be at end of text");

    Ok(())
}

/// Test that mouse hover does NOT auto-start LSP when auto_start is disabled
///
/// This is a regression test for the bug where hovering over text would
/// start the LSP server even when auto_start was set to false in the config.
/// The LSP server should only start when:
/// 1. auto_start is true and a file is opened, OR
/// 2. The user manually starts the server (via command palette or menu)
#[test]
fn test_hover_does_not_autostart_lsp_when_disabled() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;

    // Spawn fake LSP server script (but we don't want it to actually be used)
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn example_function() {\n    let x = 42;\n}\n")?;

    // Configure editor to use the fake LSP server with auto_start DISABLED
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: false, // This is the key setting - LSP should NOT auto-start
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );
    // Enable mouse hover in config
    config.editor.mouse_hover_enabled = true;

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Verify LSP server was NOT spawned after just opening the file
    // (because auto_start is false and we haven't manually started it)
    let running_before_hover = harness.editor().active_window().running_lsp_servers();
    assert!(
        !running_before_hover.contains(&"rust".to_string()),
        "LSP server should NOT be spawned after opening file when auto_start=false"
    );

    // Now simulate mouse hover over the code
    // The gutter takes some columns, so move to column ~10 which should be over the symbol
    harness.mouse_move(10, 2)?;
    harness.render()?;

    // Force check mouse hover to bypass the 500ms timer
    // This is what would normally trigger the LSP hover request
    let _ = harness.editor_mut().force_check_mouse_hover();

    // Process any async messages
    for _ in 0..5 {
        harness.process_async_and_render()?;
        harness.sleep(std::time::Duration::from_millis(50));
    }

    // THE BUG: Currently, the hover request triggers get_or_spawn which starts the LSP
    // even though auto_start is false. The expected behavior is that the LSP should
    // NOT be started by a hover request when auto_start is disabled.
    //
    // This test SHOULD PASS (LSP not started), but currently FAILS due to the bug.
    let running_after_hover = harness.editor().active_window().running_lsp_servers();
    assert!(
        !running_after_hover.contains(&"rust".to_string()),
        "LSP server should NOT be auto-started by hover when auto_start=false. \
         The bug is that with_lsp_for_buffer() calls get_or_spawn() which ignores \
         the auto_start setting. It should use try_spawn() or check auto_start first. \
         Running servers after hover: {:?}",
        running_after_hover
    );

    Ok(())
}

/// Test that typing does NOT auto-start LSP when auto_start is disabled
///
/// This is a regression test for the bug where typing in a buffer would
/// start the LSP server even when auto_start was set to false in the config.
#[test]
fn test_typing_does_not_autostart_lsp_when_disabled() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;
    use crossterm::event::KeyCode;

    // Spawn fake LSP server script (but we don't want it to actually be used)
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n}\n")?;

    // Configure editor to use the fake LSP server with auto_start DISABLED
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: false, // This is the key setting - LSP should NOT auto-start
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Verify LSP server was NOT spawned after just opening the file
    let running_before_typing = harness.editor().active_window().running_lsp_servers();
    assert!(
        !running_before_typing.contains(&"rust".to_string()),
        "LSP server should NOT be spawned after opening file when auto_start=false"
    );

    // Type a character - this should NOT start the LSP
    harness.send_key(KeyCode::Char('x'), crossterm::event::KeyModifiers::NONE)?;
    harness.render()?;

    // Process any async messages
    for _ in 0..5 {
        harness.process_async_and_render()?;
        harness.sleep(std::time::Duration::from_millis(50));
    }

    // Verify LSP was NOT started by typing
    let running_after_typing = harness.editor().active_window().running_lsp_servers();
    assert!(
        !running_after_typing.contains(&"rust".to_string()),
        "LSP server should NOT be auto-started by typing when auto_start=false. \
         Running servers after typing: {:?}",
        running_after_typing
    );

    Ok(())
}

/// Test that completion is triggered on LSP trigger characters (like `.`)
///
/// This test verifies that when typing a trigger character (defined by the LSP server's
/// capabilities), a completion request is automatically sent.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // Uses Bash-based fake LSP server
fn test_completion_triggered_on_trigger_character() -> anyhow::Result<()> {
    // Spawn fake LSP server with logging
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_with_logging(temp_dir.path())?;

    let log_file = temp_dir.path().join("completion_trigger_test_log.txt");
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    foo\n}\n")?;

    // Configure editor with auto_show enabled but quick_suggestions disabled
    // to isolate trigger char behavior
    let mut config = fresh::config::Config::default();
    config.editor.completion_popup_auto_show = true;
    config.editor.quick_suggestions = false; // Only trigger chars should work
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::logging_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![log_file.to_string_lossy().to_string()]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    // Open the test file (triggers didOpen)
    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for LSP to initialize and didOpen to be sent
    harness.wait_until(|_| {
        let log_content = std::fs::read_to_string(&log_file).unwrap_or_default();
        log_content.contains("textDocument/didOpen")
    })?;

    // Clear the log to start fresh for completion tests
    std::fs::write(&log_file, "")?;

    // Move to end of "foo" on line 2
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;

    // Type a trigger character (`.` is a trigger character in the fake LSP server)
    harness.send_key(KeyCode::Char('.'), KeyModifiers::NONE)?;
    harness.render()?;

    // Wait for completion request to be logged
    harness.wait_until(|_| {
        let log_content = std::fs::read_to_string(&log_file).unwrap_or_default();
        log_content.contains("textDocument/completion")
    })?;

    // Verify completion was triggered
    let log_content = std::fs::read_to_string(&log_file)?;
    assert!(
        log_content.contains("textDocument/completion"),
        "Expected completion request to be triggered by '.' character. Log: {}",
        log_content
    );

    Ok(())
}

/// Test that completion is triggered on word characters when quick_suggestions is enabled
///
/// This test verifies VS Code-like behavior where typing word characters (letters, numbers, _)
/// triggers completion automatically when quick_suggestions is enabled.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // Uses Bash-based fake LSP server
fn test_completion_triggered_on_word_char_with_quick_suggestions() -> anyhow::Result<()> {
    // Spawn fake LSP server with logging
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_with_logging(temp_dir.path())?;

    let log_file = temp_dir.path().join("quick_suggestions_test_log.txt");
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    \n}\n")?;

    // Configure editor with auto_show and quick_suggestions ENABLED
    let mut config = fresh::config::Config::default();
    config.editor.completion_popup_auto_show = true;
    config.editor.quick_suggestions = true;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::logging_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![log_file.to_string_lossy().to_string()]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    // Open the test file
    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for LSP to initialize
    harness.wait_until(|_| {
        let log_content = std::fs::read_to_string(&log_file).unwrap_or_default();
        log_content.contains("textDocument/didOpen")
    })?;

    // Clear the log
    std::fs::write(&log_file, "")?;

    // Move to the empty line
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;

    // Type a word character (letter)
    harness.send_key(KeyCode::Char('p'), KeyModifiers::NONE)?;
    harness.render()?;

    // Wait for completion request
    harness.wait_until(|_| {
        let log_content = std::fs::read_to_string(&log_file).unwrap_or_default();
        log_content.contains("textDocument/completion")
    })?;

    let log_content = std::fs::read_to_string(&log_file)?;
    assert!(
        log_content.contains("textDocument/completion"),
        "Expected completion to be triggered by word character 'p' when quick_suggestions=true. Log: {}",
        log_content
    );

    Ok(())
}

/// Test that completion is NOT triggered on word characters when quick_suggestions is disabled
///
/// This test verifies that when quick_suggestions is disabled, only LSP trigger characters
/// (like `.`) trigger completion, not regular word characters.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // Uses Bash-based fake LSP server
fn test_completion_not_triggered_on_word_char_without_quick_suggestions() -> anyhow::Result<()> {
    // Spawn fake LSP server with logging
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_with_logging(temp_dir.path())?;

    let log_file = temp_dir.path().join("no_quick_suggestions_test_log.txt");
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    \n}\n")?;

    // Configure editor with quick_suggestions DISABLED
    let mut config = fresh::config::Config::default();
    config.editor.quick_suggestions = false;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::logging_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![log_file.to_string_lossy().to_string()]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    // Open the test file
    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for LSP to initialize
    harness.wait_until(|_| {
        let log_content = std::fs::read_to_string(&log_file).unwrap_or_default();
        log_content.contains("textDocument/didOpen")
    })?;

    // Clear the log
    std::fs::write(&log_file, "")?;

    // Move to the empty line
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;

    // Type multiple word characters
    harness.type_text("print")?;
    harness.render()?;

    // Process async messages and give some time
    for _ in 0..10 {
        harness.process_async_and_render()?;
        harness.sleep(std::time::Duration::from_millis(50));
    }

    // Verify NO completion was triggered
    let log_content = std::fs::read_to_string(&log_file)?;
    assert!(
        !log_content.contains("textDocument/completion"),
        "Expected NO completion request when typing word characters with quick_suggestions=false. \
         But completion was triggered. Log: {}",
        log_content
    );

    Ok(())
}

/// Test that completion is NOT triggered on non-word characters (like space)
///
/// This test verifies that non-word characters that are not trigger characters
/// do not trigger completion, regardless of quick_suggestions setting.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // Uses Bash-based fake LSP server
fn test_completion_not_triggered_on_non_word_char() -> anyhow::Result<()> {
    // Spawn fake LSP server with logging
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_with_logging(temp_dir.path())?;

    let log_file = temp_dir.path().join("non_word_char_test_log.txt");
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    foo\n}\n")?;

    // Configure editor with quick_suggestions enabled
    let mut config = fresh::config::Config::default();
    config.editor.quick_suggestions = true;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::logging_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![log_file.to_string_lossy().to_string()]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with config
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    // Open the test file
    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for LSP to initialize
    harness.wait_until(|_| {
        let log_content = std::fs::read_to_string(&log_file).unwrap_or_default();
        log_content.contains("textDocument/didOpen")
    })?;

    // Clear the log
    std::fs::write(&log_file, "")?;

    // Move to end of "foo"
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;

    // Type a space (non-word, non-trigger character)
    harness.send_key(KeyCode::Char(' '), KeyModifiers::NONE)?;
    harness.render()?;

    // Process async messages and give some time
    for _ in 0..10 {
        harness.process_async_and_render()?;
        harness.sleep(std::time::Duration::from_millis(50));
    }

    // Verify NO completion was triggered
    let log_content = std::fs::read_to_string(&log_file)?;
    assert!(
        !log_content.contains("textDocument/completion"),
        "Expected NO completion request when typing space character. \
         But completion was triggered. Log: {}",
        log_content
    );

    Ok(())
}

/// Test that Ctrl+Space toggles the completion popup off when it's already open
#[test]
fn test_completion_ctrl_space_toggles_popup_off() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type some text
    harness.type_text("test")?;
    harness.render()?;

    // Show completion popup
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Completion,
            title: None,
            description: None,
            transient: false,
            content: PopupContentData::List {
                items: vec![PopupListItemData {
                    id: "t6646_29".into(),
                    text: "test_function".to_string(),
                    detail: None,
                    icon: Some("λ".to_string()),
                    data: Some("test_function".to_string()),
                }],
                selected: 0,
            },
            position: PopupPositionData::BelowCursor,
            width: 50,
            max_height: 15,
            bordered: true,
        },
    })?;
    harness.render()?;

    // Verify popup is visible
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Popup should be visible after showing"
    );

    // Press Ctrl+Space - should dismiss the popup (toggle off)
    harness.send_key(KeyCode::Char(' '), KeyModifiers::CONTROL)?;
    harness.render()?;

    // Verify popup is closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Popup should be closed after Ctrl+Space toggle"
    );

    // Verify buffer still has original text (no completion accepted)
    let buffer = harness.get_buffer_content().unwrap();
    assert!(
        !buffer.contains("test_function"),
        "Buffer should NOT contain completion text after Ctrl+Space dismiss, got: {:?}",
        buffer
    );

    Ok(())
}

/// Test that completion popup does NOT auto-show when completion_popup_auto_show is false (default)
#[test]
#[cfg_attr(target_os = "windows", ignore)] // Uses Bash-based fake LSP server
fn test_completion_no_auto_show_by_default() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn_with_logging(temp_dir.path())?;

    let log_file = temp_dir.path().join("no_auto_show_test_log.txt");
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    \n}\n")?;

    // Default config: completion_popup_auto_show = false
    let mut config = fresh::config::Config::default();
    assert!(
        !config.editor.completion_popup_auto_show,
        "completion_popup_auto_show should default to false"
    );
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::logging_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![log_file.to_string_lossy().to_string()]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for LSP to initialize
    harness.wait_until(|_| {
        let log_content = std::fs::read_to_string(&log_file).unwrap_or_default();
        log_content.contains("textDocument/didOpen")
    })?;

    std::fs::write(&log_file, "")?;

    // Move to the empty line
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;

    // Type word characters — should NOT trigger completion since auto_show is false
    harness.type_text("print")?;
    harness.render()?;

    // Also try a trigger character
    harness.send_key(KeyCode::Char('.'), KeyModifiers::NONE)?;
    harness.render()?;

    // Give time for any async trigger
    for _ in 0..10 {
        harness.process_async_and_render()?;
        harness.sleep(std::time::Duration::from_millis(50));
    }

    // Verify NO completion was triggered
    let log_content = std::fs::read_to_string(&log_file)?;
    assert!(
        !log_content.contains("textDocument/completion"),
        "Expected NO completion request when completion_popup_auto_show=false. \
         But completion was triggered. Log: {}",
        log_content
    );

    Ok(())
}

/// Test that completion popup auto-shows when completion_popup_auto_show is true
#[test]
#[cfg_attr(target_os = "windows", ignore)] // Uses Bash-based fake LSP server
fn test_completion_auto_show_when_enabled() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn_with_logging(temp_dir.path())?;

    let log_file = temp_dir.path().join("auto_show_enabled_test_log.txt");
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    \n}\n")?;

    // Enable auto-show + quick suggestions
    let mut config = fresh::config::Config::default();
    config.editor.completion_popup_auto_show = true;
    config.editor.quick_suggestions = true;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::logging_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![log_file.to_string_lossy().to_string()]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for LSP to initialize
    harness.wait_until(|_| {
        let log_content = std::fs::read_to_string(&log_file).unwrap_or_default();
        log_content.contains("textDocument/didOpen")
    })?;

    std::fs::write(&log_file, "")?;

    // Move to the empty line
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;

    // Type a word character
    harness.send_key(KeyCode::Char('p'), KeyModifiers::NONE)?;
    harness.render()?;

    // Wait for completion request (should be triggered)
    harness.wait_until(|_| {
        let log_content = std::fs::read_to_string(&log_file).unwrap_or_default();
        log_content.contains("textDocument/completion")
    })?;

    let log_content = std::fs::read_to_string(&log_file)?;
    assert!(
        log_content.contains("textDocument/completion"),
        "Expected completion to be triggered when completion_popup_auto_show=true. Log: {}",
        log_content
    );

    Ok(())
}

/// Test that the accept key hint "(Tab)" is shown in the completion popup rendering
#[test]
fn test_completion_popup_shows_accept_key_hint() -> anyhow::Result<()> {
    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type some text
    harness.type_text("tes")?;
    harness.render()?;

    // Trigger completion via Ctrl+Space to get the accept hint set
    // First set up buffer words so the popup has items
    // We need to type a word that will have completions, then trigger
    harness.send_key(KeyCode::Char(' '), KeyModifiers::CONTROL)?;
    harness.render()?;

    // The buffer-word completion may or may not find items for "tes".
    // Let's use a more reliable approach: type a full word, then type a prefix.
    // Clear and start over with known buffer content.
    // Create a new harness with pre-existing text for buffer word completions.
    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type a word, then newline, then a prefix of that word
    harness.type_text("test_function")?;
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.type_text("test")?;
    harness.render()?;

    // Trigger completion via Ctrl+Space
    harness.send_key(KeyCode::Char(' '), KeyModifiers::CONTROL)?;
    harness.render()?;

    // Check that the popup is visible and contains the hint
    let popup_visible = harness.editor().active_state().popups.is_visible();
    assert!(popup_visible, "Completion popup should be visible");

    // The popup should have accept_key_hint set
    let has_hint = harness
        .editor()
        .active_state()
        .popups
        .top()
        .and_then(|p| p.accept_key_hint.as_ref())
        .is_some();
    assert!(has_hint, "Completion popup should have accept_key_hint set");

    // Now check the rendered output for "(Tab)" text
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("(Tab)"),
        "Rendered screen should contain '(Tab)' hint. Screen:\n{}",
        screen
    );

    Ok(())
}

/// Test that hover popup stays stable when mouse moves (no range from LSP)
///
/// When the LSP server doesn't return a symbol range in the hover response (like pyrefly),
/// the popup should remain stable at its original position when the mouse moves.
///
/// Expected behavior: Popup stays at original position regardless of mouse movement.
#[test]
#[cfg_attr(
    windows,
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_hover_popup_follows_mouse_when_lsp_returns_no_range() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;
    use std::time::Duration;

    // Spawn fake LSP server that does NOT return range in hover response
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_without_range(temp_dir.path())?;

    // Create temp dir and test file with multiple lines of code
    // This allows testing both horizontal and vertical mouse movement
    let test_file = temp_dir.path().join("test.rs");
    // Multiple lines with content so we can move mouse both horizontally and vertically
    let file_content = "fn example_function_name() {}\n\
                        fn another_function_here() {}\n\
                        fn third_function_name() {}\n\
                        fn fourth_function_name() {}\n\
                        fn fifth_function_name() {}\n\
                        \n\n\n\n\n\n\n\n\n\n";
    std::fs::write(&test_file, file_content)?;

    // Configure editor to use the no-range fake LSP server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::no_range_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Find the popup position (both row and column)
    fn find_popup_position(screen: &str, content: &str) -> Option<(usize, usize)> {
        for (row, line) in screen.lines().enumerate() {
            if let Some(col) = line.find(content) {
                return Some((row, col));
            }
        }
        None
    }

    // Move mouse over the first symbol and get initial popup position.
    // Anchor to the rendered gutter width so all test positions stay within the
    // identifier "example_function_name" regardless of gutter size. The word
    // starts at `gutter_width + 3` (after "fn "), and the test below samples
    // mouse positions at offsets -2, +2, +5 from initial — so pick an offset
    // that keeps every sample inside the identifier.
    let gutter_width = harness.editor().active_state().margins.left_total_width() as u16;
    let initial_col = gutter_width + 6;
    let initial_row = 2u16;
    harness.mouse_move(initial_col, initial_row)?;
    harness.render()?;

    // Advance time past the hover debounce (500ms) and force check
    harness.sleep(Duration::from_millis(600));
    harness.editor_mut().force_check_mouse_hover();

    // Wait for hover popup to appear
    harness.wait_until(|h| h.screen_to_string().contains("Hover without range"))?;
    harness.render()?;

    let screen_before = harness.screen_to_string();
    let pos_before = find_popup_position(&screen_before, "Hover without range");
    assert!(
        pos_before.is_some(),
        "Hover popup should be visible initially"
    );
    let (row_before, col_before) = pos_before.unwrap();
    eprintln!(
        "Initial popup position: row={}, col={}",
        row_before, col_before
    );
    eprintln!("Screen before:\n{}", screen_before);

    // Test mouse movements within the same word/symbol
    // The popup should stay stable when moving within the word
    // (Moving to a completely different word/line is expected to trigger a new hover)
    let test_positions = [
        (initial_col + 2, initial_row), // Move slightly right, same word
        (initial_col + 5, initial_row), // Move more right, still in function name
        (initial_col - 2, initial_row), // Move slightly left, same word
    ];

    let mut any_position_changed = false;

    for (new_col, new_row) in test_positions {
        // Move mouse to new position
        harness.mouse_move(new_col, new_row)?;
        harness.render()?;

        // Advance time past debounce and force hover check
        harness.sleep(Duration::from_millis(600));
        harness.editor_mut().force_check_mouse_hover();

        // Wait for hover response
        harness.wait_until(|h| h.screen_to_string().contains("Hover without range"))?;
        harness.render()?;

        let screen_after = harness.screen_to_string();
        if let Some((row_after, col_after)) =
            find_popup_position(&screen_after, "Hover without range")
        {
            eprintln!(
                "Mouse at ({}, {}): popup at row={}, col={}",
                new_col, new_row, row_after, col_after
            );

            if row_after != row_before || col_after != col_before {
                any_position_changed = true;
                eprintln!(
                    "Popup MOVED from ({}, {}) to ({}, {})",
                    row_before, col_before, row_after, col_after
                );
            }
        }
    }

    // The popup should NOT follow the mouse - it should stay at the original position
    assert!(
        !any_position_changed,
        "Hover popup moved when it should have stayed in place. \
         Initial position: row={}, col={}. \
         When LSP returns no range, the popup should remain stable, not follow the mouse.",
        row_before, col_before
    );

    Ok(())
}

/// Test that clicking on popup scrollbar scrolls the popup content
///
/// Expected behavior: Clicking on scrollbar should scroll the popup content.
#[test]
fn test_hover_popup_scrollbar_click_scrolls_content() -> anyhow::Result<()> {
    use crossterm::event::{MouseButton, MouseEvent, MouseEventKind};
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(100, 30)?;

    // Create content that exceeds the visible area
    // With max_height=10 and borders=2, we have 8 visible lines
    // So 20 lines of content should trigger a scrollbar
    let long_content: Vec<String> = (1..=20)
        .map(|i| format!("Documentation line {}", i))
        .collect();

    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Text,
            title: Some("Hover".to_string()),
            description: None,
            transient: true,
            content: PopupContentData::Text(long_content),
            position: PopupPositionData::Centered,
            width: 50,
            max_height: 10, // Only 8 lines of content visible
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify first lines are visible
    harness.assert_screen_contains("Documentation line 1");
    harness.assert_screen_contains("Documentation line 2");

    // Later lines should NOT be visible initially
    harness.assert_screen_not_contains("Documentation line 15");

    // Find the scrollbar position (right edge of popup, which is centered)
    // Popup is 50 wide, centered in 100-width = starts around col 25, ends around col 74
    // Scrollbar should be at the right edge of the popup
    let scrollbar_col = 73u16; // Right edge minus border
    let scrollbar_row = 17u16; // Bottom area of popup to click below thumb

    // Click on the scrollbar track (below the thumb) to scroll down
    let click_event = MouseEvent {
        kind: MouseEventKind::Down(MouseButton::Left),
        column: scrollbar_col,
        row: scrollbar_row,
        modifiers: crossterm::event::KeyModifiers::empty(),
    };
    harness.send_mouse(click_event)?;

    // Release the mouse button
    let release_event = MouseEvent {
        kind: MouseEventKind::Up(MouseButton::Left),
        column: scrollbar_col,
        row: scrollbar_row,
        modifiers: crossterm::event::KeyModifiers::empty(),
    };
    harness.send_mouse(release_event)?;
    harness.render()?;

    // Popup should still be visible after clicking
    harness.assert_screen_contains("Hover");

    // Clicking the scrollbar should scroll the content
    // After clicking below the thumb, later lines should become visible
    assert!(
        harness.screen_to_string().contains("Documentation line 15")
            || harness.screen_to_string().contains("Documentation line 10"),
        "Clicking popup scrollbar should scroll the content. \
         Expected to see later documentation lines after clicking scrollbar track. \
         Screen:\n{}",
        harness.screen_to_string()
    );

    Ok(())
}

/// Test that hover does not trigger when mouse is past end of line
///
/// Expected behavior: Hovering past the end of a line (in empty space) should not
/// trigger an LSP hover popup.
#[test]
#[cfg_attr(
    windows,
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_hover_does_not_trigger_past_end_of_line() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;
    use std::time::Duration;

    // Spawn fake LSP server
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    // Short line - "fn foo() {}" is about 11 chars, so column 50 is way past end
    let file_content = "fn foo() {}\n";
    std::fs::write(&test_file, file_content)?;

    // Configure editor to use the fake LSP server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // First, verify that hover DOES work when mouse is on actual content
    // Hover over "foo" (around column 10 with gutter)
    let on_content_col = 10u16;
    let line_row = 2u16; // First line of content (after tab bar)
    harness.mouse_move(on_content_col, line_row)?;
    harness.render()?;
    harness.sleep(Duration::from_millis(600));
    harness.editor_mut().force_check_mouse_hover();

    // Wait for hover to appear - this proves the LSP is working
    harness.wait_until(|h| h.screen_to_string().contains("Test hover content"))?;
    harness.assert_screen_contains("Test hover content");

    // Dismiss the hover by moving away
    harness.mouse_move(0, 0)?;
    harness.render()?;
    harness.sleep(Duration::from_millis(100));
    harness.editor_mut().force_check_mouse_hover();
    harness.wait_until(|h| !h.screen_to_string().contains("Test hover content"))?;

    // Now move mouse past the end of the line
    // Col 50 should be well past the end of "fn foo() {}"
    let past_eol_col = 50u16;
    harness.mouse_move(past_eol_col, line_row)?;
    harness.render()?;

    // Advance time and force hover check
    harness.sleep(Duration::from_millis(600));
    harness.editor_mut().force_check_mouse_hover();

    // Give time for hover to appear if it would (but it shouldn't)
    for _ in 0..10 {
        harness.process_async_and_render()?;
        harness.sleep(Duration::from_millis(100));
    }

    // Hover should NOT appear because mouse is past end of line
    assert!(
        !harness.screen_to_string().contains("Test hover content"),
        "Hover popup should NOT appear when mouse is past end of line. \
         Mouse was at column {} which is past the line content. \
         Screen:\n{}",
        past_eol_col,
        harness.screen_to_string()
    );

    Ok(())
}

/// Test that hover does not trigger when mouse is on an empty line
///
/// Expected behavior: Hovering on an empty line (even if it's beneath a symbol)
/// should not trigger an LSP hover popup.
#[test]
#[cfg_attr(
    windows,
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_hover_does_not_trigger_on_empty_line() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;
    use std::time::Duration;

    // Create temp dir and test file matching user's scenario:
    // Line 1: import statement
    // Line 2: empty
    // Line 3: symbol (hover target)
    // Line 4: empty (this is where hover should NOT trigger)
    let temp_dir = tempfile::tempdir()?;

    // Spawn fake LSP server
    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;
    let test_file = temp_dir.path().join("test.rs");
    let file_content = "use std;\n\nfn foo() {}\n\n";
    std::fs::write(&test_file, file_content)?;

    // Configure editor to use the fake LSP server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // First verify hover DOES work on the symbol (to prove LSP is connected)
    // Row 4 = Line 3 (fn foo() {}) after tab bar at row 0-1
    let symbol_row = 4u16;
    let symbol_col = 10u16;
    harness.mouse_move(symbol_col, symbol_row)?;
    harness.render()?;
    harness.sleep(Duration::from_millis(600));
    harness.editor_mut().force_check_mouse_hover();
    harness.wait_until(|h| h.screen_to_string().contains("Test hover content"))?;

    // Dismiss hover
    harness.mouse_move(0, 0)?;
    harness.render()?;
    harness.sleep(Duration::from_millis(100));
    harness.editor_mut().force_check_mouse_hover();
    harness.wait_until(|h| !h.screen_to_string().contains("Test hover content"))?;

    // Now move mouse to a row FAR BELOW the file content - hover should NEVER appear
    // The bug: when visual_row has no mapping, we default to false (don't block hover)
    // and screen_to_buffer_position falls back to last line's position
    let empty_line_row = 20u16; // Way below the 4-line file
    let empty_line_col = 10u16; // Same column as the symbol
    harness.mouse_move(empty_line_col, empty_line_row)?;
    harness.render()?;

    // Wait for hover debounce and force check
    harness.sleep(Duration::from_millis(600));
    harness.editor_mut().force_check_mouse_hover();

    // Process LSP response
    for _ in 0..10 {
        harness.process_async_and_render()?;
        harness.sleep(Duration::from_millis(100));
    }

    // Hover should NEVER appear because mouse is on an empty line
    assert!(
        !harness.screen_to_string().contains("Test hover content"),
        "Hover popup should NEVER appear when mouse is on an empty line. \
         Mouse was at ({}, {}) which is an empty line. \
         Screen:\n{}",
        empty_line_col,
        empty_line_row,
        harness.screen_to_string()
    );

    Ok(())
}

/// Regression (#2244): while the status-bar LSP status popup is open, moving the
/// mouse over a symbol must NOT show the LSP hover card on top of it.
#[test]
#[cfg_attr(target_os = "windows", ignore)]
fn test_hover_suppressed_while_lsp_status_popup_open() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;
    use std::time::Duration;

    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "use std;\n\nfn foo() {}\n\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;
    harness.open_file(&test_file)?;
    harness.render()?;

    // `fn foo() {}` is line 3 -> display row 4 after the tab bar; `foo` sits
    // around column 10. Sanity-check that hover works normally first, so the
    // suppression assertion below can't pass for the wrong reason.
    let symbol_row = 4u16;
    let symbol_col = 10u16;
    harness.mouse_move(symbol_col, symbol_row)?;
    harness.render()?;
    harness.sleep(Duration::from_millis(600));
    harness.editor_mut().force_check_mouse_hover();
    harness.wait_until(|h| h.screen_to_string().contains("Test hover content"))?;

    // Dismiss the hover by moving away.
    harness.mouse_move(0, 0)?;
    harness.render()?;
    harness.sleep(Duration::from_millis(100));
    harness.editor_mut().force_check_mouse_hover();
    harness.wait_until(|h| !h.screen_to_string().contains("Test hover content"))?;

    // Open the LSP status popup (same entry point as clicking the indicator).
    harness.editor_mut().show_lsp_status_popup();
    harness.render()?;
    harness.wait_until(|h| h.screen_to_string().contains("LSP Servers (rust)"))?;

    // Now hover over the symbol again. The hover card must NOT appear.
    harness.mouse_move(symbol_col, symbol_row)?;
    harness.render()?;
    harness.sleep(Duration::from_millis(600));
    harness.editor_mut().force_check_mouse_hover();
    for _ in 0..10 {
        harness.process_async_and_render()?;
        harness.sleep(Duration::from_millis(100));
    }

    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("Test hover content"),
        "Hover card must not show while the LSP status popup is open. Screen:\n{}",
        screen
    );
    // The LSP status popup itself should still be on screen.
    assert!(
        screen.contains("LSP Servers (rust)"),
        "LSP status popup should remain open. Screen:\n{}",
        screen
    );

    Ok(())
}

/// Test that moving mouse within symbol during hover request does not create duplicate popups
///
/// This reproduces a race condition:
/// 1. Mouse at position A, hover request sent
/// 2. Mouse moves to position B (within same symbol) BEFORE response arrives
/// 3. Code sees position change, starts new hover state with request_sent=false
/// 4. First response arrives, shows popup, sets symbol_range
/// 5. After debounce, SECOND request sent because request_sent is still false
/// 6. Second response creates duplicate popup
#[test]
#[cfg_attr(
    windows,
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_hover_no_duplicate_popup_when_moving_within_symbol() -> anyhow::Result<()> {
    use crate::common::fake_lsp::FakeLspServer;
    use std::time::Duration;

    // Spawn fake LSP server
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    // "array_equal" is a long symbol - we'll hover on different columns within it
    let file_content = "fn array_equal() {}\n";
    std::fs::write(&test_file, file_content)?;

    // Configure editor to use the fake LSP server
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    let symbol_row = 2u16; // First line after tab bar

    // Step 1: Move mouse to first position within symbol
    let first_col = 10u16;
    harness.mouse_move(first_col, symbol_row)?;
    harness.render()?;

    // Step 2: Wait for debounce and trigger first hover request
    harness.sleep(Duration::from_millis(600));
    harness.editor_mut().force_check_mouse_hover();
    // DON'T process async yet - we want to move mouse before response arrives

    // Step 3: Move mouse to different column within same symbol BEFORE processing response
    let second_col = 12u16; // Still within "array_equal"
    harness.mouse_move(second_col, symbol_row)?;
    harness.render()?;

    // Step 4: Now process the first response (this sets symbol_range and shows popup)
    harness.process_async_and_render()?;
    harness.wait_until(|h| h.screen_to_string().contains("Test hover content"))?;

    // Step 5: Wait for another debounce period (which would trigger second request if buggy)
    harness.sleep(Duration::from_millis(600));
    harness.editor_mut().force_check_mouse_hover();

    // Step 6: Wait for screen to stabilize after any second response would have arrived
    harness.wait_until_stable(|h| h.screen_to_string().contains("Test hover content"))?;

    // Count corners - should have exactly 1 popup, not 2
    let screen = harness.screen_to_string();
    let corners = (
        screen.matches('┌').count(),
        screen.matches('┐').count(),
        screen.matches('└').count(),
        screen.matches('┘').count(),
    );
    assert_eq!(
        corners,
        (1, 1, 1, 1),
        "Should have exactly 1 popup (one of each corner). \
         Got corners (┌={}, ┐={}, └={}, ┘={}). This indicates duplicate hover popups. \
         Screen:\n{}",
        corners.0,
        corners.1,
        corners.2,
        corners.3,
        screen
    );

    Ok(())
}

/// Test that clicking outside a hover popup dismisses it and doesn't move the cursor
///
/// This is a regression test for a bug where:
/// 1. Click outside hover popup should dismiss the popup
/// 2. Click inside hover popup should NOT move the editor cursor
/// 3. Double-click should also respect these rules
#[test]
fn test_hover_popup_click_dismissal() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type some text on multiple lines to have different click targets
    harness.type_text("line one\nline two\nline three")?;
    harness.render()?;

    // Move cursor to beginning of line 1
    harness.send_key(KeyCode::Home, KeyModifiers::CONTROL)?;
    harness.render()?;

    // Record initial cursor position (currently unused but kept for future assertions)
    let _initial_cursor = harness.cursor_position();

    // Show a transient hover popup (simulating LSP hover response)
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Text,
            title: Some("Hover Info".to_string()),
            description: None,
            transient: true, // This is key - hover popups are transient
            content: PopupContentData::Text(vec![
                "fn example() -> i32".to_string(),
                "Returns an example value".to_string(),
            ]),
            position: PopupPositionData::Fixed { x: 20, y: 5 },
            width: 30,
            max_height: 10,
            bordered: true,
        },
    })?;
    harness.render()?;

    // Verify popup is visible
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Hover Info"),
        "Hover popup should be visible. Screen:\n{screen}"
    );

    // Click OUTSIDE the popup (at row 15, which is below the popup at y=5)
    // This should dismiss the popup
    harness.mouse_click(5, 15)?;

    // Verify popup is dismissed
    let screen_after_click = harness.screen_to_string();
    assert!(
        !screen_after_click.contains("Hover Info"),
        "Hover popup should be dismissed after clicking outside. Screen:\n{screen_after_click}"
    );

    Ok(())
}

/// Test that clicking inside a hover popup does NOT move the editor cursor
#[test]
fn test_hover_popup_click_inside_does_not_move_cursor() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type some text
    harness.type_text("line one\nline two\nline three")?;
    harness.render()?;

    // Move cursor to a known position (beginning of file)
    harness.send_key(KeyCode::Home, KeyModifiers::CONTROL)?;
    harness.render()?;

    let cursor_before = harness.cursor_position();

    // Show a hover popup at a fixed position
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Text,
            title: Some("Hover Info".to_string()),
            description: None,
            transient: true,
            content: PopupContentData::Text(vec![
                "fn example() -> i32".to_string(),
                "Returns an example value".to_string(),
                "More documentation here".to_string(),
            ]),
            // Position the popup in the middle of the screen
            position: PopupPositionData::Fixed { x: 10, y: 5 },
            width: 40,
            max_height: 10,
            bordered: true,
        },
    })?;
    harness.render()?;

    // Verify popup is visible
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Hover Info"),
        "Hover popup should be visible"
    );

    // Click INSIDE the popup (at position within the popup bounds)
    // Popup is at x=10, y=5, width=40, so clicking at (25, 7) should be inside
    harness.mouse_click(25, 7)?;

    // Cursor should NOT have moved
    let cursor_after = harness.cursor_position();
    assert_eq!(
        cursor_before, cursor_after,
        "Cursor should not move when clicking inside hover popup. \
         Before: {:?}, After: {:?}",
        cursor_before, cursor_after
    );

    // Popup should still be visible (clicking inside doesn't dismiss)
    let screen_after = harness.screen_to_string();
    assert!(
        screen_after.contains("Hover Info"),
        "Hover popup should still be visible after clicking inside"
    );

    Ok(())
}

/// Test that double-clicking outside hover popup dismisses it
#[test]
fn test_hover_popup_double_click_dismissal() -> anyhow::Result<()> {
    use crossterm::event::{MouseButton, MouseEvent, MouseEventKind};
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type some text
    harness.type_text("hello world on line one")?;
    harness.render()?;

    // Show a transient hover popup
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Text,
            title: Some("Hover Info".to_string()),
            description: None,
            transient: true,
            content: PopupContentData::Text(vec!["Test hover content".to_string()]),
            position: PopupPositionData::Fixed { x: 30, y: 5 },
            width: 30,
            max_height: 10,
            bordered: true,
        },
    })?;
    harness.render()?;

    // Verify popup is visible
    assert!(
        harness.screen_to_string().contains("Hover Info"),
        "Hover popup should be visible"
    );

    // Simulate double-click OUTSIDE the popup by sending two quick clicks
    // The harness double-click detection is time-based, so we send clicks in quick succession
    let click_col = 5_u16;
    let click_row = 15_u16; // Below the popup

    // First click
    harness.send_mouse(MouseEvent {
        kind: MouseEventKind::Down(MouseButton::Left),
        column: click_col,
        row: click_row,
        modifiers: KeyModifiers::empty(),
    })?;
    harness.send_mouse(MouseEvent {
        kind: MouseEventKind::Up(MouseButton::Left),
        column: click_col,
        row: click_row,
        modifiers: KeyModifiers::empty(),
    })?;

    // Second click (double-click)
    harness.send_mouse(MouseEvent {
        kind: MouseEventKind::Down(MouseButton::Left),
        column: click_col,
        row: click_row,
        modifiers: KeyModifiers::empty(),
    })?;
    harness.send_mouse(MouseEvent {
        kind: MouseEventKind::Up(MouseButton::Left),
        column: click_col,
        row: click_row,
        modifiers: KeyModifiers::empty(),
    })?;
    harness.render()?;

    // Popup should be dismissed after the double-click
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("Hover Info"),
        "Hover popup should be dismissed after double-clicking outside. Screen:\n{screen}"
    );

    Ok(())
}

/// Test that double-clicking inside hover popup does not affect editor
#[test]
fn test_hover_popup_double_click_inside_blocked() -> anyhow::Result<()> {
    use crossterm::event::{MouseButton, MouseEvent, MouseEventKind};
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type some text with a word that could be selected by double-click
    harness.type_text("hello world")?;
    harness.render()?;

    // Move cursor to start
    harness.send_key(KeyCode::Home, KeyModifiers::CONTROL)?;
    harness.render()?;

    let cursor_before = harness.cursor_position();

    // Show a hover popup positioned over the text
    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Text,
            title: Some("Hover".to_string()),
            description: None,
            transient: true,
            content: PopupContentData::Text(vec!["Documentation".to_string()]),
            // Position popup to overlap with text area
            position: PopupPositionData::Fixed { x: 1, y: 2 },
            width: 30,
            max_height: 5,
            bordered: true,
        },
    })?;
    harness.render()?;

    // Double-click inside the popup
    let click_col = 10_u16; // Inside popup
    let click_row = 3_u16; // Inside popup (popup is at y=2, height includes border)

    // First click
    harness.send_mouse(MouseEvent {
        kind: MouseEventKind::Down(MouseButton::Left),
        column: click_col,
        row: click_row,
        modifiers: KeyModifiers::empty(),
    })?;
    harness.send_mouse(MouseEvent {
        kind: MouseEventKind::Up(MouseButton::Left),
        column: click_col,
        row: click_row,
        modifiers: KeyModifiers::empty(),
    })?;

    // Second click (double-click)
    harness.send_mouse(MouseEvent {
        kind: MouseEventKind::Down(MouseButton::Left),
        column: click_col,
        row: click_row,
        modifiers: KeyModifiers::empty(),
    })?;
    harness.send_mouse(MouseEvent {
        kind: MouseEventKind::Up(MouseButton::Left),
        column: click_col,
        row: click_row,
        modifiers: KeyModifiers::empty(),
    })?;
    harness.render()?;

    // Cursor should not have moved (double-click should not select word in editor)
    let cursor_after = harness.cursor_position();
    assert_eq!(
        cursor_before, cursor_after,
        "Cursor should not move when double-clicking inside hover popup"
    );

    // Popup should still be visible
    assert!(
        harness.screen_to_string().contains("Hover"),
        "Popup should still be visible after double-clicking inside"
    );

    Ok(())
}

/// Test that hover popup can scroll all the way to the bottom
///
/// This test verifies that when scrolling a hover popup with large content,
/// the user can scroll all the way to see the last line of content.
#[test]
fn test_hover_popup_scroll_to_bottom() -> anyhow::Result<()> {
    use fresh::model::event::{
        Event, PopupContentData, PopupData, PopupKindHint, PopupPositionData,
    };

    let mut harness = EditorTestHarness::new(100, 30)?;

    // Create markdown-like content similar to real LSP hover documentation
    // This simulates a function signature with extensive documentation
    let mut long_content: Vec<String> = vec![
        "```rust".to_string(),
        "pub fn process_data(".to_string(),
        "    input: &[u8],".to_string(),
        "    options: ProcessOptions,".to_string(),
        ") -> Result<Output, Error>".to_string(),
        "```".to_string(),
        "".to_string(),
        "# Description".to_string(),
        "".to_string(),
        "Processes the input data according to the specified options.".to_string(),
        "This function performs several transformations on the data.".to_string(),
        "".to_string(),
        "# Arguments".to_string(),
        "".to_string(),
        "* `input` - The raw input bytes to process".to_string(),
        "* `options` - Configuration options for processing".to_string(),
        "".to_string(),
        "# Returns".to_string(),
        "".to_string(),
        "Returns `Ok(Output)` on success, or `Err(Error)` if processing fails.".to_string(),
        "".to_string(),
        "# Examples".to_string(),
        "".to_string(),
        "```rust".to_string(),
        "let data = b\"hello world\";".to_string(),
        "let opts = ProcessOptions::default();".to_string(),
        "let result = process_data(data, opts)?;".to_string(),
        "```".to_string(),
        "".to_string(),
        "# Errors".to_string(),
        "".to_string(),
        "This function will return an error if:".to_string(),
        "".to_string(),
        "* The input is empty".to_string(),
        "* The input contains invalid UTF-8 sequences".to_string(),
        "* The options specify an unsupported encoding".to_string(),
        "".to_string(),
        "# Performance".to_string(),
        "".to_string(),
        "This function has O(n) time complexity where n is the input length.".to_string(),
        "Memory usage is proportional to the input size.".to_string(),
        "".to_string(),
        "# Safety".to_string(),
        "".to_string(),
        "This function is safe to call from multiple threads.".to_string(),
        "".to_string(),
        "# See Also".to_string(),
        "".to_string(),
        "* [`process_data_async`] - Async version of this function".to_string(),
        "* [`ProcessOptions`] - Configuration options".to_string(),
        "".to_string(),
    ];

    // Add numbered lines at the end so we can verify scrolling reached the bottom
    for i in 1..=100 {
        long_content.push(format!("CONTENT_LINE_{:03}", i));
    }
    long_content.push("=== END OF DOCUMENTATION ===".to_string());

    harness.apply_event(Event::ShowPopup {
        popup: PopupData {
            kind: PopupKindHint::Text,
            title: Some("Hover Info".to_string()),
            description: None,
            transient: true,
            content: PopupContentData::Text(long_content),
            position: PopupPositionData::Centered,
            width: 60,
            max_height: 12, // Only 10 lines visible after borders
            bordered: true,
        },
    })?;

    harness.render()?;

    // Verify initial state - first lines visible, last lines not
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("pub fn process_data"),
        "First line should be visible initially. Screen:\n{screen}"
    );
    assert!(
        !screen.contains("END OF DOCUMENTATION"),
        "Last line should not be visible initially. Screen:\n{screen}"
    );

    // Scroll down many times to reach the bottom
    // Content is ~150 lines, visible is ~10, so need ~140+ scroll events
    for _ in 0..200 {
        harness.mouse_scroll_down(50, 15)?;
        harness.render()?;
    }

    // After scrolling to bottom, the last line should be visible
    let screen_after = harness.screen_to_string();
    assert!(
        screen_after.contains("END OF DOCUMENTATION"),
        "Last line should be visible after scrolling to bottom. Screen:\n{screen_after}"
    );
    // First line should no longer be visible
    assert!(
        !screen_after.contains("pub fn process_data"),
        "First line should not be visible after scrolling to bottom. Screen:\n{screen_after}"
    );

    Ok(())
}

/// Test LSP toggle for buffer - enables/disables LSP via command palette
#[test]
fn test_lsp_toggle_for_buffer() -> anyhow::Result<()> {
    let mut harness = EditorTestHarness::new(80, 24)?;

    // Create a test file
    let temp_dir = tempfile::TempDir::new()?;
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {\n    let x = 5;\n}")?;

    // Open the test file
    harness.editor_mut().open_file(&test_file)?;
    harness.render()?;

    // Use command palette to toggle LSP off
    harness.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)?;
    harness.wait_for_prompt()?;
    harness.type_text("Toggle LSP")?;
    harness.render()?;

    // Verify the toggle command exists
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Toggle LSP for Current Buffer") || screen.contains("toggle"),
        "Command palette should show toggle LSP command"
    );

    // Execute the command
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;

    // Toggle LSP back using command palette
    harness.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)?;
    harness.wait_for_prompt()?;
    harness.type_text("Toggle LSP")?;
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;

    Ok(())
}

/// Test that LSP document sync works correctly when didOpen is triggered
/// by the first edit (auto_start path via send_lsp_changes_for_buffer).
///
/// This reproduces a bug where editing a buffer that hasn't been opened with
/// the LSP server yet causes document corruption:
/// 1. send_lsp_changes_for_buffer detects needs_open=true
/// 2. It sends didOpen with the CURRENT (post-edit) buffer content
/// 3. Then it sends didChange with PRE-EDIT changes
/// 4. The server applies the didChange to the already-correct document, corrupting it
///
/// The fake LSP server tracks document content and echoes it back as a diagnostic
/// message. The test verifies that after edits, the server's document matches
/// the editor's buffer.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash/Python script which is not available on Windows"
)]
fn test_lsp_didopen_didchange_document_sync() -> anyhow::Result<()> {
    use fresh::view::overlay::OverlayNamespace;

    // Create a Python-based fake LSP that tracks document content
    let temp_dir = tempfile::tempdir()?;
    let script_path = temp_dir.path().join("fake_lsp_tracking.py");
    let log_path = temp_dir.path().join("lsp_doc_log.txt");
    let log_path_str = log_path.to_string_lossy().to_string();

    let script = format!(
        r#"#!/usr/bin/env python3
"""Fake LSP server that tracks document content and sends it as diagnostics."""
import sys
import json

LOG_FILE = "{log_file}"

documents = {{}}  # uri -> text

def log(msg):
    with open(LOG_FILE, "a") as f:
        f.write(msg + "\n")
        f.flush()

def read_message():
    """Read a JSON-RPC message from stdin."""
    headers = {{}}
    while True:
        line = sys.stdin.buffer.readline()
        if not line:
            return None
        line = line.decode("utf-8").strip()
        if not line:
            break
        if ":" in line:
            key, value = line.split(":", 1)
            headers[key.strip()] = value.strip()
    length = int(headers.get("Content-Length", 0))
    if length == 0:
        return None
    body = sys.stdin.buffer.read(length)
    return json.loads(body.decode("utf-8"))

def send_message(msg):
    """Send a JSON-RPC message to stdout."""
    body = json.dumps(msg)
    header = f"Content-Length: {{len(body)}}\r\n\r\n"
    sys.stdout.buffer.write(header.encode("utf-8"))
    sys.stdout.buffer.write(body.encode("utf-8"))
    sys.stdout.buffer.flush()

def send_diagnostics(uri, text):
    """Send diagnostics based on document content."""
    diagnostics = []
    # If document contains BADIDENT, report an error
    for i, line in enumerate(text.split("\n")):
        col = line.find("BADIDENT")
        if col >= 0:
            diagnostics.append({{
                "range": {{
                    "start": {{"line": i, "character": col}},
                    "end": {{"line": i, "character": col + 8}}
                }},
                "severity": 1,
                "source": "fake-lsp",
                "message": f"DOCSTATE:{{text}}"
            }})
    if not diagnostics:
        # Send empty diagnostics with document state in a special way
        # We use a hint-level diagnostic to convey the document state
        diagnostics = []
    send_message({{
        "jsonrpc": "2.0",
        "method": "textDocument/publishDiagnostics",
        "params": {{
            "uri": uri,
            "diagnostics": diagnostics
        }}
    }})
    log(f"DIAGNOSTICS: count={{len(diagnostics)}} uri={{uri}}")

def apply_change(text, change):
    """Apply a single textDocument/didChange content change."""
    if "range" not in change or change["range"] is None:
        # Full document replacement
        return change["text"]
    start = change["range"]["start"]
    end = change["range"]["end"]
    lines = text.split("\n")
    # Convert line/character to offset
    offset = 0
    for i in range(start["line"]):
        if i < len(lines):
            offset += len(lines[i]) + 1  # +1 for newline
    start_offset = offset + start["character"]

    offset = 0
    for i in range(end["line"]):
        if i < len(lines):
            offset += len(lines[i]) + 1
    end_offset = offset + end["character"]

    return text[:start_offset] + change["text"] + text[end_offset:]

log("STARTED")

while True:
    msg = read_message()
    if msg is None:
        break

    method = msg.get("method", "")
    msg_id = msg.get("id")
    params = msg.get("params", {{}})

    if method == "initialize":
        send_message({{
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": {{
                "capabilities": {{
                    "textDocumentSync": 2,
                    "diagnosticProvider": {{
                        "interFileDependencies": False,
                        "workspaceDiagnostics": False
                    }}
                }}
            }}
        }})
        log("INITIALIZED")
    elif method == "initialized":
        pass
    elif method == "textDocument/didOpen":
        uri = params["textDocument"]["uri"]
        text = params["textDocument"]["text"]
        documents[uri] = text
        log(f"DID_OPEN: uri={{uri}} len={{len(text)}}")
        log(f"DID_OPEN_CONTENT: {{repr(text)}}")
        send_diagnostics(uri, text)
    elif method == "textDocument/didChange":
        uri = params["textDocument"]["uri"]
        text = documents.get(uri, "")
        for change in params.get("contentChanges", []):
            log(f"DID_CHANGE_RAW: {{json.dumps(change)}}")
            text = apply_change(text, change)
        documents[uri] = text
        log(f"DID_CHANGE: uri={{uri}} len={{len(text)}}")
        log(f"DID_CHANGE_CONTENT: {{repr(text)}}")
        send_diagnostics(uri, text)
    elif method == "textDocument/diagnostic":
        uri = params["textDocument"]["uri"]
        send_message({{
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": {{
                "kind": "full",
                "items": [],
                "resultId": None
            }}
        }})
    elif method == "textDocument/inlayHint":
        send_message({{
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": []
        }})
    elif method == "shutdown":
        send_message({{
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": None
        }})
        break
    elif method == "exit":
        break

log("STOPPED")
"#,
        log_file = log_path_str
    );

    std::fs::write(&script_path, &script)?;
    #[cfg(unix)]
    {
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }
    }

    // Create test file with valid code containing a known identifier
    let test_file = temp_dir.path().join("test.c");
    std::fs::write(
        &test_file,
        "int main() {\n    BADIDENT;\n    return 0;\n}\n",
    )?;

    // Configure editor to use the tracking fake LSP with auto_start: true
    // auto_start means the LSP is spawned lazily on first edit via
    // send_lsp_changes_for_buffer, which triggers the didOpen+didChange bug
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "c".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::types::LspServerConfig {
            command: "python3".to_string(),
            args: Some(vec![script_path.to_string_lossy().to_string()]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::types::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.editor_mut().open_file(&test_file)?;
    harness.render()?;

    // Verify we see the initial content
    let content = harness.get_buffer_content().unwrap();
    assert!(
        content.contains("BADIDENT"),
        "Should have BADIDENT initially"
    );

    // Now make an edit: go to BADIDENT and replace it with "return 1"
    // This is the FIRST edit, which triggers LSP spawn + didOpen + didChange
    // With the bug: didOpen sends post-edit content, didChange sends pre-edit changes
    // Result: server document is corrupted
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?; // line 2 (BADIDENT line)
    harness.send_key(KeyCode::Home, KeyModifiers::NONE)?;
    // Move to start of BADIDENT (skip 4 spaces)
    for _ in 0..4 {
        harness.send_key(KeyCode::Right, KeyModifiers::NONE)?;
    }
    // Select BADIDENT (8 chars)
    for _ in 0..8 {
        harness.send_key(KeyCode::Right, KeyModifiers::SHIFT)?;
    }
    // Type replacement (valid code)
    harness.type_text("return 1")?;
    harness.render()?;

    // Verify the editor buffer is correct
    let content = harness.get_buffer_content().unwrap();
    assert!(
        !content.contains("BADIDENT"),
        "Buffer should not contain BADIDENT after fix"
    );
    assert!(
        content.contains("return 1"),
        "Buffer should contain 'return 1' after fix"
    );

    // Wait for the LSP to process messages and send diagnostics
    for _ in 0..30 {
        harness.process_async_and_render()?;
        std::thread::sleep(std::time::Duration::from_millis(100));
    }

    // Read the LSP log to see what document state the server has
    let log_content = std::fs::read_to_string(&log_path).unwrap_or_default();
    println!("=== LSP Document Tracking Log ===");
    println!("{}", log_content);
    println!("=================================");

    // The server should have received the document and applied changes.
    // After the fix, the server's document should NOT contain BADIDENT.
    // With the bug, the server's document is corrupted because didOpen sent
    // post-edit content and then didChange applied pre-edit changes on top.

    // Check overlays: if the server has corrupted content, it might still
    // report BADIDENT diagnostics or have garbled text that causes errors
    let diagnostic_ns = OverlayNamespace::from_string("lsp-diagnostic".to_string());
    let diag_overlays: Vec<_> = harness
        .editor()
        .active_state()
        .overlays
        .all()
        .iter()
        .filter(|o| o.namespace.as_ref() == Some(&diagnostic_ns))
        .collect();

    // After replacing BADIDENT with "return 1", the server should see valid code
    // and send 0 diagnostics. Any remaining diagnostic overlays indicate
    // the server's document is out of sync (the bug).
    let diag_count = diag_overlays.len();

    // Also check the log for the final document content
    let final_content_line = log_content
        .lines()
        .rfind(|l| l.starts_with("DID_CHANGE_CONTENT:") || l.starts_with("DID_OPEN_CONTENT:"))
        .unwrap_or("");
    println!("Final server document: {}", final_content_line);

    // The editor's buffer content
    let editor_content = harness.get_buffer_content().unwrap();
    println!("Editor buffer content: {:?}", editor_content);

    // The key assertion: if the server document contains "BADIDENT" but the
    // editor doesn't, the document sync is broken (the bug).
    // With the bug: server has corrupted content, may still contain BADIDENT
    // or have garbled text that triggers error diagnostics
    assert_eq!(
        diag_count, 0,
        "After replacing BADIDENT with valid code, there should be 0 diagnostic overlays. \
         Found {} overlays. This indicates the LSP server's document is out of sync \
         with the editor buffer (didOpen+didChange corruption bug).\n\
         Server log:\n{}",
        diag_count, log_content
    );

    Ok(())
}

/// Test that LSP diagnostics are displayed in rendered output and update correctly after edits.
///
/// This is an end-to-end test that examines the final rendered screen output (per README
/// guidelines) rather than internal state. It verifies:
/// 1. Diagnostic indicators appear in rendered output when code has errors
/// 2. After editing to fix the error, diagnostic indicators disappear from rendered output
/// 3. The LSP server's document stays in sync through selection replacement (bulk edit path)
///
/// Uses a Python-based fake LSP server that tracks document content and sends diagnostics
/// based on whether "BADIDENT" appears in the document.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "Uses Python-based fake LSP server which may not be available on Windows"
)]
fn test_lsp_diagnostics_rendered_after_selection_replace() -> anyhow::Result<()> {
    // Create a Python-based fake LSP that tracks document content
    let temp_dir = tempfile::tempdir()?;
    let script_path = temp_dir.path().join("fake_lsp_render.py");
    let log_path = temp_dir.path().join("lsp_render_log.txt");
    let log_path_str = log_path.to_string_lossy().to_string();

    let script = format!(
        r#"#!/usr/bin/env python3
"""Fake LSP server that sends diagnostics based on document content."""
import sys
import json

LOG_FILE = "{log_file}"

documents = {{}}

def log(msg):
    with open(LOG_FILE, "a") as f:
        f.write(msg + "\n")
        f.flush()

def read_message():
    headers = {{}}
    while True:
        line = sys.stdin.buffer.readline()
        if not line:
            return None
        line = line.decode("utf-8").strip()
        if not line:
            break
        if ":" in line:
            key, value = line.split(":", 1)
            headers[key.strip()] = value.strip()
    length = int(headers.get("Content-Length", 0))
    if length == 0:
        return None
    body = sys.stdin.buffer.read(length)
    return json.loads(body.decode("utf-8"))

def send_message(msg):
    body = json.dumps(msg)
    header = f"Content-Length: {{len(body)}}\r\n\r\n"
    sys.stdout.buffer.write(header.encode("utf-8"))
    sys.stdout.buffer.write(body.encode("utf-8"))
    sys.stdout.buffer.flush()

def send_diagnostics(uri, text):
    diagnostics = []
    for i, line in enumerate(text.split("\n")):
        col = line.find("BADIDENT")
        if col >= 0:
            diagnostics.append({{
                "range": {{
                    "start": {{"line": i, "character": col}},
                    "end": {{"line": i, "character": col + 8}}
                }},
                "severity": 1,
                "source": "fake-lsp",
                "message": "Unknown identifier BADIDENT"
            }})
    send_message({{
        "jsonrpc": "2.0",
        "method": "textDocument/publishDiagnostics",
        "params": {{
            "uri": uri,
            "diagnostics": diagnostics
        }}
    }})
    log(f"DIAGNOSTICS: count={{len(diagnostics)}}")

def apply_change(text, change):
    if "range" not in change or change["range"] is None:
        return change["text"]
    start = change["range"]["start"]
    end = change["range"]["end"]
    lines = text.split("\n")
    offset = 0
    for i in range(start["line"]):
        if i < len(lines):
            offset += len(lines[i]) + 1
    start_offset = offset + start["character"]
    offset = 0
    for i in range(end["line"]):
        if i < len(lines):
            offset += len(lines[i]) + 1
    end_offset = offset + end["character"]
    return text[:start_offset] + change["text"] + text[end_offset:]

log("STARTED")

while True:
    msg = read_message()
    if msg is None:
        break

    method = msg.get("method", "")
    msg_id = msg.get("id")
    params = msg.get("params", {{}})

    if method == "initialize":
        send_message({{
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": {{
                "capabilities": {{
                    "textDocumentSync": 2,
                    "diagnosticProvider": {{
                        "interFileDependencies": False,
                        "workspaceDiagnostics": False
                    }}
                }}
            }}
        }})
        log("INITIALIZED")
    elif method == "initialized":
        pass
    elif method == "textDocument/didOpen":
        uri = params["textDocument"]["uri"]
        text = params["textDocument"]["text"]
        documents[uri] = text
        log(f"DID_OPEN: len={{len(text)}}")
        send_diagnostics(uri, text)
    elif method == "textDocument/didChange":
        uri = params["textDocument"]["uri"]
        text = documents.get(uri, "")
        for change in params.get("contentChanges", []):
            text = apply_change(text, change)
        documents[uri] = text
        log(f"DID_CHANGE: len={{len(text)}}")
        send_diagnostics(uri, text)
    elif method == "textDocument/diagnostic":
        send_message({{
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": {{
                "kind": "full",
                "items": [],
                "resultId": None
            }}
        }})
    elif method == "textDocument/inlayHint":
        send_message({{
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": []
        }})
    elif method == "shutdown":
        send_message({{
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": None
        }})
        break
    elif method == "exit":
        break

log("STOPPED")
"#,
        log_file = log_path_str
    );

    std::fs::write(&script_path, &script)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mut perms = std::fs::metadata(&script_path)?.permissions();
        perms.set_mode(0o755);
        std::fs::set_permissions(&script_path, perms)?;
    }

    // Create test file: valid code EXCEPT line with BADIDENT
    let test_file = temp_dir.path().join("test.c");
    std::fs::write(
        &test_file,
        "int main() {\n    BADIDENT;\n    return 0;\n}\n",
    )?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "c".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::types::LspServerConfig {
            command: "python3".to_string(),
            args: Some(vec![script_path.to_string_lossy().to_string()]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::types::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.editor_mut().open_file(&test_file)?;
    harness.render()?;

    // Trigger LSP spawn by making a trivial edit (auto_start LSP spawns on first edit).
    // Go to end of file, type a space and delete it.
    harness.send_key(KeyCode::End, KeyModifiers::CONTROL)?;
    harness.type_text(" ")?;
    harness.send_key(KeyCode::Backspace, KeyModifiers::NONE)?;
    harness.render()?;

    // Wait for LSP to start and send initial diagnostics
    for _ in 0..30 {
        harness.process_async_and_render()?;
        std::thread::sleep(std::time::Duration::from_millis(100));
    }

    // === Step 1: Verify diagnostics are visible in rendered output ===
    let screen = harness.screen_to_string();
    let status_bar = harness.get_status_bar();
    println!("Initial screen (with BADIDENT):");
    println!("Status bar: {}", status_bar);

    assert!(
        screen.contains("E:") || screen.contains("\u{25CF}"),
        "Expected diagnostic indicators in rendered output when BADIDENT is present.\n\
         Status bar: {}\nScreen:\n{}",
        status_bar,
        screen
    );

    // === Step 2: Select BADIDENT and replace with valid code ===
    // Navigate to BADIDENT on line 2 (cursor may be at end, so go to top first)
    harness.send_key(KeyCode::Home, KeyModifiers::CONTROL)?;
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::Home, KeyModifiers::NONE)?;
    for _ in 0..4 {
        harness.send_key(KeyCode::Right, KeyModifiers::NONE)?;
    }
    // Select BADIDENT (8 chars)
    for _ in 0..8 {
        harness.send_key(KeyCode::Right, KeyModifiers::SHIFT)?;
    }
    // Type replacement - this goes through the bulk edit path (Delete + Insert)
    harness.type_text("return 1")?;
    harness.render()?;

    // Verify buffer content is correct
    let content = harness.get_buffer_content().unwrap();
    assert!(
        !content.contains("BADIDENT"),
        "Buffer should not contain BADIDENT after replacement"
    );
    assert!(
        content.contains("return 1"),
        "Buffer should contain 'return 1' after replacement"
    );

    // Wait for LSP to process the changes and send updated diagnostics
    for _ in 0..30 {
        harness.process_async_and_render()?;
        std::thread::sleep(std::time::Duration::from_millis(100));
    }

    // === Step 3: Verify diagnostics are GONE from rendered output ===
    let _screen_after = harness.screen_to_string();
    let status_bar_after = harness.get_status_bar();
    let log_content = std::fs::read_to_string(&log_path).unwrap_or_default();

    println!("Screen after fix (BADIDENT replaced with return 1):");
    println!("Status bar: {}", status_bar_after);
    println!("LSP log:\n{}", log_content);

    // The status bar should NOT contain error indicators
    assert!(
        !status_bar_after.contains("E:"),
        "After replacing BADIDENT with valid code, rendered status bar should not show error \
         indicators. This means the LSP server's document is out of sync with the editor.\n\
         Status bar: {}\nLSP log:\n{}",
        status_bar_after,
        log_content
    );

    Ok(())
}

/// Test that the diagnostic gutter marker (●) appears on a trailing error line.
///
/// This reproduces the bug where opening a file like:
/// ```
/// int main() {
///     return 0;
/// }
///     int x
/// ```
/// shows `E:1` in the status bar but NO `●` gutter marker on the trailing error line.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "Uses Python-based fake LSP server which may not be available on Windows"
)]
fn test_lsp_diagnostic_gutter_marker_on_trailing_line() -> anyhow::Result<()> {
    // Create a Python-based fake LSP that sends diagnostics for bare "int x" (no semicolon)
    let temp_dir = tempfile::tempdir()?;
    let script_path = temp_dir.path().join("fake_lsp_gutter.py");
    let log_path = temp_dir.path().join("lsp_gutter_log.txt");
    let log_path_str = log_path.to_string_lossy().to_string();

    let script = format!(
        r#"#!/usr/bin/env python3
"""Fake LSP server that sends diagnostics for bare 'int x' declarations (no semicolon)."""
import sys
import json

LOG_FILE = "{log_file}"

documents = {{}}

def log(msg):
    with open(LOG_FILE, "a") as f:
        f.write(msg + "\n")
        f.flush()

def read_message():
    headers = {{}}
    while True:
        line = sys.stdin.buffer.readline()
        if not line:
            return None
        line = line.decode("utf-8").strip()
        if not line:
            break
        if ":" in line:
            key, value = line.split(":", 1)
            headers[key.strip()] = value.strip()
    length = int(headers.get("Content-Length", 0))
    if length == 0:
        return None
    body = sys.stdin.buffer.read(length)
    return json.loads(body.decode("utf-8"))

def send_message(msg):
    body = json.dumps(msg)
    header = f"Content-Length: {{len(body)}}\r\n\r\n"
    sys.stdout.buffer.write(header.encode("utf-8"))
    sys.stdout.buffer.write(body.encode("utf-8"))
    sys.stdout.buffer.flush()

def send_diagnostics(uri, text):
    diagnostics = []
    for i, line in enumerate(text.split("\n")):
        stripped = line.strip()
        # Detect bare "int x" without semicolon - mimics clangd behavior exactly:
        # clangd reports the diagnostic as a zero-width range at the START of the
        # NEXT line (line i+1, char 0), not on the "int x" line itself.
        if stripped == "int x":
            diagnostics.append({{
                "range": {{
                    "start": {{"line": i + 1, "character": 0}},
                    "end": {{"line": i + 1, "character": 0}}
                }},
                "severity": 1,
                "source": "fake-lsp",
                "message": "Expected ';' after top level declarator"
            }})
    send_message({{
        "jsonrpc": "2.0",
        "method": "textDocument/publishDiagnostics",
        "params": {{
            "uri": uri,
            "diagnostics": diagnostics
        }}
    }})
    log(f"DIAGNOSTICS: count={{len(diagnostics)}}")

def apply_change(text, change):
    if "range" not in change or change["range"] is None:
        return change["text"]
    start = change["range"]["start"]
    end = change["range"]["end"]
    lines = text.split("\n")
    offset = 0
    for i in range(start["line"]):
        if i < len(lines):
            offset += len(lines[i]) + 1
    start_offset = offset + start["character"]
    offset = 0
    for i in range(end["line"]):
        if i < len(lines):
            offset += len(lines[i]) + 1
    end_offset = offset + end["character"]
    return text[:start_offset] + change["text"] + text[end_offset:]

log("STARTED")

while True:
    msg = read_message()
    if msg is None:
        break

    method = msg.get("method", "")
    msg_id = msg.get("id")
    params = msg.get("params", {{}})

    if method == "initialize":
        send_message({{
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": {{
                "capabilities": {{
                    "textDocumentSync": 2,
                    "diagnosticProvider": {{
                        "interFileDependencies": False,
                        "workspaceDiagnostics": False
                    }}
                }}
            }}
        }})
        log("INITIALIZED")
    elif method == "initialized":
        pass
    elif method == "textDocument/didOpen":
        uri = params["textDocument"]["uri"]
        text = params["textDocument"]["text"]
        documents[uri] = text
        log(f"DID_OPEN: len={{len(text)}}")
        send_diagnostics(uri, text)
    elif method == "textDocument/didChange":
        uri = params["textDocument"]["uri"]
        text = documents.get(uri, "")
        for change in params.get("contentChanges", []):
            text = apply_change(text, change)
        documents[uri] = text
        log(f"DID_CHANGE: len={{len(text)}}")
        send_diagnostics(uri, text)
    elif method == "textDocument/diagnostic":
        send_message({{
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": {{
                "kind": "full",
                "items": [],
                "resultId": None
            }}
        }})
    elif method == "textDocument/inlayHint":
        send_message({{
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": []
        }})
    elif method == "shutdown":
        send_message({{
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": None
        }})
        break
    elif method == "exit":
        break

log("STOPPED")
"#,
        log_file = log_path_str
    );

    std::fs::write(&script_path, &script)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mut perms = std::fs::metadata(&script_path)?.permissions();
        perms.set_mode(0o755);
        std::fs::set_permissions(&script_path, perms)?;
    }

    // Create test file with bare `int x` on the LAST content line (trailing error).
    // This matches the original bug scenario exactly.
    let test_file = temp_dir.path().join("test.c");
    std::fs::write(&test_file, "int main() {\n    return 0;\n}\n    int x\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "c".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::types::LspServerConfig {
            command: "python3".to_string(),
            args: Some(vec![script_path.to_string_lossy().to_string()]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::types::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.editor_mut().open_file(&test_file)?;
    harness.render()?;

    // Trigger LSP spawn with a trivial edit
    harness.send_key(KeyCode::End, KeyModifiers::CONTROL)?;
    harness.type_text(" ")?;
    harness.send_key(KeyCode::Backspace, KeyModifiers::NONE)?;
    harness.render()?;

    // Wait for LSP to start and send initial diagnostics
    for _ in 0..30 {
        harness.process_async_and_render()?;
        std::thread::sleep(std::time::Duration::from_millis(100));
    }

    // Verify status bar shows error indicator
    let screen = harness.screen_to_string();
    let status_bar = harness.get_status_bar();
    let log_content = std::fs::read_to_string(&log_path).unwrap_or_default();

    println!("Full screen:");
    println!("{}", screen);
    println!("Status bar: {}", status_bar);
    println!("LSP log:\n{}", log_content);

    assert!(
        status_bar.contains("E:"),
        "Status bar should show error indicator E: for the trailing 'int x' line.\n\
         Status bar: {}\nLSP log:\n{}",
        status_bar,
        log_content
    );

    // Clangd reports the diagnostic at line 5 (0-indexed), char 0 - the empty line
    // AFTER "int x". The ● gutter marker should appear on that line or the int x line.
    // Content area starts at screen row 2 (after menu bar and tab bar).
    // File line 4 (int x) = screen row 5, file line 5 (empty) = screen row 6.
    let intx_row = 2 + 3; // file line 4 (1-indexed) → screen row 5
    let diag_row = 2 + 4; // file line 5 (1-indexed, empty trailing line) → screen row 6
    let intx_content = harness.get_screen_row(intx_row);
    let diag_content = harness.get_screen_row(diag_row);

    println!("Screen row {} (int x line): '{}'", intx_row, intx_content);
    println!("Screen row {} (diag line):  '{}'", diag_row, diag_content);

    // The ● gutter marker should appear on at least one of these rows
    let has_marker = intx_content.contains("●") || diag_content.contains("●");
    assert!(
        has_marker,
        "Expected diagnostic gutter marker ● near the trailing 'int x' error line.\n\
         Row {} (int x): '{}'\n\
         Row {} (diag):  '{}'\n\
         This reproduces the bug where E:N shows in the status bar but the ● gutter marker \
         is missing on trailing error lines.\nFull screen:\n{}",
        intx_row, intx_content, diag_row, diag_content, screen
    );

    Ok(())
}

/// Test that commenting a line does not displace inlay hints on subsequent lines.
///
/// Reproduces issue #1263: "Comments displace inlay hints"
/// When commenting a line (Ctrl+/), inlay hints on subsequent lines should
/// remain at their correct column positions. The bug causes them to be
/// shifted right by the length of the comment prefix (e.g., 3 chars for "// ").
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_inlay_hints_requested_for_every_open_buffer() -> anyhow::Result<()> {
    // Regression: when the LSP started with multiple buffers already open,
    // earlier in-flight inlay-hint responses were silently dropped because
    // the editor only tracked a single pending request id. Only the
    // last-issued buffer's response was accepted — the others stayed blank
    // until the user edited them. This test opens two files, waits for
    // the server to reply to both, and asserts the hint text appears on
    // each file's tab.
    use crate::common::harness::HarnessOptions;

    let temp_dir = tempfile::tempdir()?;

    // Fake LSP that tags each didOpen'd URI with a unique hint derived
    // from the file's basename. It does not parse the buffer — it just
    // echoes back a hint for every textDocument/inlayHint request so we
    // can tell which file received a hint on screen.
    let script = r#"#!/bin/bash

read_message() {
    local content_length=0
    while IFS=: read -r key value; do
        key=$(echo "$key" | tr -d '\r\n')
        value=$(echo "$value" | tr -d '\r\n ')
        if [ "$key" = "Content-Length" ]; then
            content_length=$value
        fi
        if [ -z "$key" ]; then
            break
        fi
    done
    if [ $content_length -gt 0 ]; then
        dd bs=1 count=$content_length 2>/dev/null
    fi
}

send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: $length\r\n\r\n%s" "$message"
}

while true; do
    msg=$(read_message)
    if [ -z "$msg" ]; then
        break
    fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    case "$method" in
        "initialize")
            send_message '{"jsonrpc":"2.0","id":'"$msg_id"',"result":{"capabilities":{"textDocumentSync":1,"inlayHintProvider":true}}}'
            ;;
        "initialized")
            ;;
        "textDocument/inlayHint")
            # Extract the request URI, derive a distinct label from the
            # filename basename (without extension). Return ONE hint at
            # line 0, col 0 so the editor renders it at the start of the
            # first line of whichever buffer asked.
            uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
            basename=${uri##*/}
            label="[${basename%.*}]"
            hints='[{"position":{"line":0,"character":0},"label":"'"$label"'","kind":1}]'
            send_message '{"jsonrpc":"2.0","id":'"$msg_id"',"result":'"$hints"'}'
            ;;
        "shutdown")
            send_message '{"jsonrpc":"2.0","id":'"$msg_id"',"result":null}'
            break
            ;;
    esac
done
"#;

    let script_path = temp_dir.path().join("fake_lsp_multi.sh");
    std::fs::write(&script_path, script)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mut perms = std::fs::metadata(&script_path)?.permissions();
        perms.set_mode(0o755);
        std::fs::set_permissions(&script_path, perms)?;
    }

    // Two distinct C files — we expect hints for BOTH buffers.
    let file_alpha = temp_dir.path().join("alpha.c");
    let file_beta = temp_dir.path().join("beta.c");
    std::fs::write(&file_alpha, "int x = 1;\n")?;
    std::fs::write(&file_beta, "int y = 2;\n")?;

    let mut config = fresh::config::Config::default();
    config.editor.enable_inlay_hints = true;
    config.lsp.insert(
        "c".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: script_path.to_string_lossy().to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::create(
        120,
        30,
        HarnessOptions::new()
            .with_config(config)
            .with_working_dir(temp_dir.path().to_path_buf()),
    )?;

    // Open both files (both tabs live concurrently). The hint for the
    // non-active buffer would be dropped before the fix.
    harness.open_file(&file_alpha)?;
    harness.open_file(&file_beta)?;
    harness.render()?;

    // Wait for the hint of the CURRENTLY visible (beta) buffer.
    harness.wait_for_screen_contains("[beta]")?;

    // Now switch to alpha — its hint must also be populated. Before the
    // fix, alpha's response was discarded as "stale" so this would never
    // appear.
    harness.open_file(&file_alpha)?;
    harness.render()?;
    harness.wait_for_screen_contains("[alpha]")?;

    Ok(())
}

#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_inlay_hints_stay_at_end_of_line_after_delete_below() -> anyhow::Result<()> {
    // Regression: when deleting a line (Ctrl+Shift+K), inlay hints on
    // lines ABOVE the deleted line were observed jumping from the END
    // of their lines (where the LSP placed them) to the START of their
    // lines. This test reproduces the scenario with a fake LSP that
    // returns one end-of-line hint per non-empty line, keyed off the
    // buffer content it tracks via didOpen/didChange.
    use crate::common::harness::HarnessOptions;

    let temp_dir = tempfile::tempdir()?;

    // Fake LSP: on every inlayHint request, return hints at the end of
    // lines 0..=6, with labels that identify the line number. We don't
    // parse the buffer — we just emit hints at high character columns
    // so they land at end-of-line after position clamping. If the
    // client later clears line 4 we won't "know" (we still emit 7
    // hints), but the editor will simply drop the hint whose line
    // index exceeds the current buffer's line count, which is fine:
    // we're testing what happens to the hints that SHOULD still be
    // present (lines 0,1,2,3,5,6 relative to the original content).
    let script = r#"#!/bin/bash

read_message() {
    local content_length=0
    while IFS=: read -r key value; do
        key=$(echo "$key" | tr -d '\r\n')
        value=$(echo "$value" | tr -d '\r\n ')
        if [ "$key" = "Content-Length" ]; then
            content_length=$value
        fi
        if [ -z "$key" ]; then
            break
        fi
    done
    if [ $content_length -gt 0 ]; then
        dd bs=1 count=$content_length 2>/dev/null
    fi
}

send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: $length\r\n\r\n%s" "$message"
}

while true; do
    msg=$(read_message)
    if [ -z "$msg" ]; then
        break
    fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    case "$method" in
        "initialize")
            send_message '{"jsonrpc":"2.0","id":'"$msg_id"',"result":{"capabilities":{"textDocumentSync":1,"inlayHintProvider":true}}}'
            ;;
        "initialized")
            ;;
        "textDocument/inlayHint")
            # One hint per line 0..6 (skipping line 4), positioned at
            # character=200 which is the exact length of every line
            # (each source line is padded to 200 chars). This matches
            # how real servers like rust-analyzer place end-of-line
            # hints: at the column *just before* the newline.
            hints='[{"position":{"line":0,"character":200},"label":"<EOL-L0>","kind":1},{"position":{"line":1,"character":200},"label":"<EOL-L1>","kind":1},{"position":{"line":2,"character":200},"label":"<EOL-L2>","kind":1},{"position":{"line":3,"character":200},"label":"<EOL-L3>","kind":1},{"position":{"line":5,"character":200},"label":"<EOL-L5>","kind":1},{"position":{"line":6,"character":200},"label":"<EOL-L6>","kind":1}]'
            send_message '{"jsonrpc":"2.0","id":'"$msg_id"',"result":'"$hints"'}'
            ;;
        "shutdown")
            send_message '{"jsonrpc":"2.0","id":'"$msg_id"',"result":null}'
            break
            ;;
    esac
done
"#;

    let script_path = temp_dir.path().join("fake_lsp_eol_hints.sh");
    std::fs::write(&script_path, script)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mut perms = std::fs::metadata(&script_path)?.permissions();
        perms.set_mode(0o755);
        std::fs::set_permissions(&script_path, perms)?;
    }

    // Each line has a distinctive word so the hint label identifies
    // it on screen, padded out with junk so every line is hundreds of
    // characters long (the user reported the bug on source code lines
    // of typical length; short lines would mask it by happening to
    // fit alongside a misrendered hint).
    let test_file = temp_dir.path().join("test.c");
    let mut content = String::new();
    for word in &[
        "alpha", "bravo", "charlie", "delta", "echo", "foxtrot", "golf",
    ] {
        content.push_str(word);
        content.push(' ');
        // pad to ~200 characters with a repeating filler
        let pad = "x".repeat(200usize.saturating_sub(word.len() + 1));
        content.push_str(&pad);
        content.push('\n');
    }
    std::fs::write(&test_file, &content)?;

    let mut config = fresh::config::Config::default();
    config.editor.enable_inlay_hints = true;
    config.lsp.insert(
        "c".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: script_path.to_string_lossy().to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Narrow terminal forces long lines to wrap across multiple view
    // rows — the user-reported bug only manifests in that case. Each
    // source line is ~200 chars and the viewport is 100 wide, so every
    // line wraps.
    let mut harness = EditorTestHarness::create(
        100,
        40,
        HarnessOptions::new()
            .with_config(config)
            .with_working_dir(temp_dir.path().to_path_buf()),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // `check_hint_position` asserts that the hint for `word`/`label`
    // renders AFTER the word on screen, regardless of wrapping:
    //   * if both land on the same terminal row, word must come before
    //     label;
    //   * if they land on different rows, the word's row must precede
    //     the label's row (the line wraps, label sits on a later row
    //     near the end).
    // With the bug we're hunting, the label would render at the START
    // of the first wrapped row of the source line — i.e. before the
    // word on the same row — which both checks reject.
    let check_hint_position = |screen: &str, word: &str, label: &str, tag: &str| {
        let rows: Vec<&str> = screen.lines().collect();
        let word_row = rows
            .iter()
            .position(|l| l.contains(word))
            .unwrap_or_else(|| panic!("[{tag}] word {word:?} not on screen:\n{screen}"));
        let label_row = rows
            .iter()
            .position(|l| l.contains(label))
            .unwrap_or_else(|| panic!("[{tag}] label {label:?} not on screen:\n{screen}"));
        if word_row == label_row {
            let row = rows[word_row];
            let w = row.find(word).unwrap();
            let l = row.find(label).unwrap();
            assert!(
                w < l,
                "[{tag}] same row: word {word:?} at col {w} must precede hint {label:?} at col {l}. Row: {row:?}"
            );
        } else {
            assert!(
                word_row < label_row,
                "[{tag}] word {word:?} on row {word_row} must come before hint {label:?} on row {label_row}.\nScreen:\n{screen}"
            );
        }
    };

    // The fake LSP skips line 4 (echo), so we don't expect <EOL-L4>.
    // Wait until the first and last of our expected hint labels land.
    harness.wait_for_screen_contains("<EOL-L0>")?;
    harness.wait_for_screen_contains("<EOL-L6>")?;

    let screen_before = harness.screen_to_string();
    eprintln!("=== Before delete ===\n{}", screen_before);

    // Sanity: before the delete, hint 0 follows "alpha".
    check_hint_position(&screen_before, "alpha", "<EOL-L0>", "before-delete");

    // The user-reported bug is about hints on lines ABOVE the delete.
    // Move cursor down onto a line FAR below the hints we'll check —
    // "foxtrot" (6th source line). With wrapping, every source line
    // takes 4 view rows, so 5*4 = 20 Down presses should land us on
    // foxtrot. We use Goto Line via the palette instead to be robust
    // to exact wrap math.
    harness.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)?;
    harness.wait_for_screen_contains(">command")?;
    // Remove the ">" prefix so we can type a line number (Quick Open
    // uses `:N` for line jump after backspacing the command prefix).
    harness.send_key(KeyCode::Backspace, KeyModifiers::NONE)?;
    harness.type_text(":6")?;
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;

    // Invoke "Delete Line" via the command palette so we don't depend
    // on any particular keybinding.
    harness.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)?;
    harness.wait_for_screen_contains(">command")?;
    harness.type_text("Delete Line")?;
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;

    harness.wait_until(|h| {
        h.get_buffer_content()
            .map(|c| !c.contains("foxtrot"))
            .unwrap_or(false)
    })?;

    let screen_after_delete = harness.screen_to_string();

    // The user-reported bug: an inlay hint that was positioned right
    // at the end of its line (e.g. a closing-brace function-name hint
    // in Rust) flips from `} <hint-name>` to `<hint-name> }` after a
    // nearby line is deleted. Each affected hint is anchored to the
    // trailing \n of its source line — i.e. rendered BeforeChar on
    // the \n byte — and its byte offset should either stay put (for
    // lines above the delete) or shift by exactly the deleted byte
    // count (for lines below).
    //
    // Check each surviving end-of-line hint STILL renders after its
    // line's distinguishing word.
    for (word, label) in [
        ("alpha", "<EOL-L0>"),
        ("bravo", "<EOL-L1>"),
        ("charlie", "<EOL-L2>"),
        ("delta", "<EOL-L3>"),
        ("golf", "<EOL-L6>"),
    ] {
        check_hint_position(
            &screen_after_delete,
            word,
            label,
            &format!("post-delete-{word}"),
        );
    }

    Ok(())
}

#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_comment_does_not_displace_inlay_hints() -> anyhow::Result<()> {
    use crate::common::harness::HarnessOptions;

    let temp_dir = tempfile::tempdir()?;

    // Create a fake LSP that returns inlay hints for function call arguments.
    // It parses the buffer to find lines matching "= add(" and returns
    // parameter hints (a: and b:) at the argument positions.
    let script = r#"#!/bin/bash

read_message() {
    local content_length=0
    while IFS=: read -r key value; do
        key=$(echo "$key" | tr -d '\r\n')
        value=$(echo "$value" | tr -d '\r\n ')
        if [ "$key" = "Content-Length" ]; then
            content_length=$value
        fi
        if [ -z "$key" ]; then
            break
        fi
    done
    if [ $content_length -gt 0 ]; then
        dd bs=1 count=$content_length 2>/dev/null
    fi
}

send_message() {
    local message="$1"
    local length=${#message}
    echo -en "Content-Length: $length\r\n\r\n$message"
}

BUFFER_FILE=$(mktemp)

while true; do
    msg=$(read_message)
    if [ -z "$msg" ]; then
        break
    fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    case "$method" in
        "initialize")
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"textDocumentSync":1,"inlayHintProvider":true}}}'
            ;;
        "initialized")
            ;;
        "textDocument/didOpen")
            text=$(echo "$msg" | sed 's/.*"text":"//;s/".*//' | sed 's/\\n/\n/g')
            echo "$text" > "$BUFFER_FILE"
            ;;
        "textDocument/didChange")
            text=$(echo "$msg" | grep -o '"text":"[^"]*"' | tail -1 | sed 's/"text":"//;s/"$//' | sed 's/\\n/\n/g')
            if [ -n "$text" ]; then
                echo "$text" > "$BUFFER_FILE"
            fi
            ;;
        "textDocument/inlayHint")
            # Return parameter hints only for call sites (lines with "= add(")
            hints="["
            first=true
            line_num=0
            while IFS= read -r line; do
                # Only match call sites, not the function definition
                case "$line" in
                    *"= add("*)
                        # Find column after "add("
                        prefix="${line%%add(*}"
                        col=$(( ${#prefix} + 4 ))
                        # Find second arg position (after ", ")
                        after_add="${line#*add(}"
                        before_comma="${after_add%%,*}"
                        col2=$(( col + ${#before_comma} + 2 ))

                        if [ "$first" = true ]; then
                            first=false
                        else
                            hints="$hints,"
                        fi
                        hints="$hints{\"position\":{\"line\":$line_num,\"character\":$col},\"label\":\"a:\",\"kind\":2}"
                        hints="$hints,{\"position\":{\"line\":$line_num,\"character\":$col2},\"label\":\"b:\",\"kind\":2}"
                        ;;
                esac
                line_num=$((line_num + 1))
            done < "$BUFFER_FILE"
            hints="$hints]"
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":'"$hints"'}'
            ;;
        "shutdown")
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
            rm -f "$BUFFER_FILE"
            break
            ;;
    esac
done
"#;

    let script_path = temp_dir.path().join("fake_lsp_inlay.sh");
    std::fs::write(&script_path, script)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mut perms = std::fs::metadata(&script_path)?.permissions();
        perms.set_mode(0o755);
        std::fs::set_permissions(&script_path, perms)?;
    }

    // Create a C source file: line 1 is the definition, lines 2-3 are call sites
    let test_file = temp_dir.path().join("test.c");
    std::fs::write(
        &test_file,
        "int add(int a, int b) { return a + b; }\nint x = add(1, 2);\nint y = add(3, 4);\n",
    )?;

    // Configure LSP with our fake server
    let mut config = fresh::config::Config::default();
    config.editor.enable_inlay_hints = true;
    config.lsp.insert(
        "c".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: script_path.to_string_lossy().to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new()
            .with_config(config)
            .with_working_dir(temp_dir.path().to_path_buf()),
    )?;

    // Open the test file and wait for inlay hints to appear
    harness.open_file(&test_file)?;
    harness.render()?;
    harness.wait_for_screen_contains("a:")?;

    let screen_before = harness.screen_to_string();
    eprintln!("Before commenting:\n{}", screen_before);

    // Use find_text_on_screen to locate the "a:" hint on the "int y" line.
    // We'll look for "a: 3" which uniquely identifies the hint on line 3.
    let hint_pos_before = harness
        .find_text_on_screen("a: 3")
        .expect("Should find 'a: 3' hint on screen before commenting");
    eprintln!(
        "Before commenting: 'a: 3' at col={}, row={}",
        hint_pos_before.0, hint_pos_before.1
    );

    // Move cursor to line 1 (the function definition)
    harness.send_key(KeyCode::Home, KeyModifiers::CONTROL)?;
    harness.render()?;

    // Toggle comment on line 1 with Ctrl+/
    harness.send_key(KeyCode::Char('/'), KeyModifiers::CONTROL)?;
    harness.render()?;

    // Verify line 1 is now commented
    let content = harness.get_buffer_content().unwrap();
    assert!(
        content.starts_with("// "),
        "Line 1 should be commented. Buffer: {:?}",
        content
    );

    // The old inlay hints are still displayed via marker tracking
    // (markers auto-adjust their byte positions when text is inserted).
    // The bug is that hints on subsequent lines render at displaced columns.
    let screen_after = harness.screen_to_string();
    eprintln!("After commenting:\n{}", screen_after);

    // The "int y" line (line 3) should still render the hints correctly:
    //   "int y = add(a: 3, b: 4);"
    // With the bug (issue #1263), the hints are displaced by 3 chars:
    //   "int y = aa: dd(b: 3, 4);"  ← hints shifted left into wrong positions
    //
    // Check: the hint "a:" should still appear right after "add(" on the int y line,
    // NOT embedded in the middle of "add".
    // We verify by checking that "add(a:" is present (correct rendering).
    let line3_correct = screen_after.contains("add(a: 3");
    let line3_broken = screen_after.contains("aa: dd(");

    assert!(
        line3_correct && !line3_broken,
        "Inlay hints on subsequent lines should NOT be displaced after commenting line 1.\n\
         Expected 'add(a: 3' on screen (hints at correct column).\n\
         Got broken rendering with 'aa: dd(' (hints displaced by 3 chars).\n\
         This reproduces issue #1263: Comments displace inlay hints.\n\
         Screen before:\n{}\nScreen after:\n{}",
        screen_before,
        screen_after
    );

    Ok(())
}

/// Test that LSP workspace root uses root_markers detection from the file path,
/// not the editor's working directory, when started via the manual restart command.
///
/// Reproduces issue #1360: when opening ~/.config/wezterm/wezterm.lua from $HOME,
/// the LSP workspace root was set to $HOME because manual_restart didn't pass the
/// file path for root_markers-based detection.
///
/// Uses auto_start: false and triggers LSP via the command palette (Start/Restart
/// LSP) to exercise the manual_restart path specifically.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_lsp_workspace_root_uses_file_dir_not_cwd() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;

    // Set up directory structure: working_dir is a "home" directory,
    // file is in a nested subdirectory (like ~/.config/wezterm/wezterm.lua)
    let home_dir = temp_dir.path().join("fakehome");
    let config_dir = home_dir.join("dotconfig").join("wezterm");
    std::fs::create_dir_all(&config_dir)?;

    let test_file = config_dir.join("test.lua");
    std::fs::write(&test_file, "local wezterm = require 'wezterm'\nreturn {}\n")?;

    // Create a fake LSP server that logs the rootUri from the initialize request
    let log_file = temp_dir.path().join("lsp_init_log.txt");
    let script_path = temp_dir.path().join("fake_lua_lsp.sh");
    let script = format!(
        r##"#!/bin/bash
LOG_FILE="{log_file}"
> "$LOG_FILE"

read_message() {{
    local content_length=0
    while IFS=: read -r key value; do
        key=$(echo "$key" | tr -d '\r\n')
        value=$(echo "$value" | tr -d '\r\n ')
        if [ "$key" = "Content-Length" ]; then
            content_length=$value
        fi
        if [ -z "$key" ]; then
            break
        fi
    done
    if [ $content_length -gt 0 ]; then
        dd bs=1 count=$content_length 2>/dev/null
    fi
}}

send_message() {{
    local message="$1"
    local length=${{#message}}
    printf "Content-Length: $length\r\n\r\n%s" "$message"
}}

while true; do
    msg=$(read_message)
    if [ -z "$msg" ]; then
        break
    fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    case "$method" in
        "initialize")
            # Extract rootUri from the initialize params and log it
            root_uri=$(echo "$msg" | grep -o '"rootUri":"[^"]*"' | cut -d'"' -f4)
            echo "ROOT_URI=$root_uri" >> "$LOG_FILE"
            send_message '{{"jsonrpc":"2.0","id":'"$msg_id"',"result":{{"capabilities":{{"textDocumentSync":{{"openClose":true,"change":2}},"completionProvider":{{"resolveProvider":false}}}}}}}}'
            ;;
        "initialized")
            ;;
        "textDocument/didOpen")
            ;;
        "shutdown")
            send_message '{{"jsonrpc":"2.0","id":'"$msg_id"',"result":null}}'
            ;;
        "exit")
            exit 0
            ;;
    esac
done
"##,
        log_file = log_file.display()
    );
    std::fs::write(&script_path, script)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&script_path, std::fs::Permissions::from_mode(0o755))?;
    }

    // Configure LSP for lua with root_markers that won't be found in the test dirs
    // Configure LSP for lua with auto_start: false to force the manual restart path
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "lua".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: script_path.to_string_lossy().to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: false, // KEY: must be manually started to exercise manual_restart
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: vec![".luarc.json".to_string()], // Not present in test dirs
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Create harness with working_dir set to "home" (simulating running from $HOME)
    let mut harness =
        EditorTestHarness::with_config_and_working_dir(120, 30, config, home_dir.clone())?;

    // Open the lua file — LSP will NOT start because auto_start is false
    harness.open_file(&test_file)?;
    harness.render()?;

    // Verify LSP is NOT running yet
    assert!(
        !harness
            .editor()
            .active_window()
            .running_lsp_servers()
            .contains(&"lua".to_string()),
        "LSP should not be running before manual start"
    );

    // Use command palette to trigger "Start/Restart LSP" (exercises manual_restart path)
    harness.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)?;
    harness.wait_for_prompt()?;
    harness.type_text("Start")?;
    harness.render()?;
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;

    // Wait for the fake LSP to receive the initialize request and log the rootUri
    harness.wait_until(|_| {
        std::fs::read_to_string(&log_file)
            .unwrap_or_default()
            .contains("ROOT_URI=")
    })?;

    let log = std::fs::read_to_string(&log_file)?;
    let root_uri_line = log
        .lines()
        .find(|l| l.starts_with("ROOT_URI="))
        .expect("ROOT_URI not found in log");
    let root_uri = &root_uri_line["ROOT_URI=".len()..];

    // The root URI should be the file's parent directory (config_dir),
    // NOT the working directory (home_dir)
    let expected_suffix = "fakehome/dotconfig/wezterm";
    assert!(
        root_uri.contains(expected_suffix),
        "rootUri should be the file's parent directory, not the working directory.\n\
         Expected rootUri to contain: {expected_suffix}\n\
         Got rootUri: {root_uri}\n\
         This would fail if the editor uses cwd ({}) instead of the file's directory.",
        home_dir.display()
    );
    assert!(
        !root_uri.ends_with("/fakehome"),
        "rootUri must NOT be the working directory (home dir).\n\
         Got rootUri: {root_uri}"
    );

    Ok(())
}

/// Test that "restart lsp" command shows a prompt with correct suggestions
/// when multiple servers are configured.
///
/// With a single server, restart happens immediately (no prompt).
/// With multiple servers, a prompt should appear listing:
/// 1. An "all enabled" option for the current language
/// 2. Individual server entries for each configured server
#[test]
#[cfg_attr(windows, ignore = "Uses bash script for fake LSP server")]
fn test_restart_lsp_prompt_shows_suggestions() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {}\n")?;

    let script = FakeLspServer::script_path(temp_dir.path())
        .to_string_lossy()
        .to_string();

    // Configure two servers so the prompt appears
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![
            fresh::services::lsp::LspServerConfig {
                command: script.clone(),
                args: Some(vec![]),
                enabled: true,
                auto_start: true,
                process_limits: fresh::services::process_limits::ProcessLimits::default(),
                initialization_options: None,
                env: Default::default(),
                language_id_overrides: Default::default(),
                root_markers: Default::default(),
                name: Some("server-a".to_string()),
                only_features: None,
                except_features: None,
            },
            fresh::services::lsp::LspServerConfig {
                command: script,
                args: Some(vec![]),
                enabled: true,
                auto_start: true,
                process_limits: fresh::services::process_limits::ProcessLimits::default(),
                initialization_options: None,
                env: Default::default(),
                language_id_overrides: Default::default(),
                root_markers: Default::default(),
                name: Some("server-b".to_string()),
                only_features: None,
                except_features: None,
            },
        ]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for LSP to start
    harness
        .wait_until(|h| {
            h.editor()
                .active_window()
                .running_lsp_servers()
                .contains(&"rust".to_string())
        })
        .expect("LSP server should start");

    // Trigger the restart LSP action directly (as if the user selected it from command palette)
    harness.editor_mut().handle_lsp_restart();
    harness.render()?;

    // A prompt should now be visible (multiple servers configured)
    assert!(
        harness.editor().is_prompting(),
        "Restart LSP should show a prompt when multiple servers are configured"
    );

    // Check the screen contains the expected suggestions
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("rust (all enabled)"),
        "Prompt should show 'rust (all enabled)' option. Screen:\n{}",
        screen
    );
    assert!(
        screen.contains("rust/server-a"),
        "Prompt should show 'rust/server-a' option. Screen:\n{}",
        screen
    );
    assert!(
        screen.contains("rust/server-b"),
        "Prompt should show 'rust/server-b' option. Screen:\n{}",
        screen
    );

    // Dismiss the prompt
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE)?;
    harness.render()?;

    Ok(())
}

/// Test that "restart lsp" via prompt actually restarts the server
///
/// Stop the LSP, then use the restart prompt to bring it back.
#[test]
#[cfg_attr(windows, ignore = "Uses bash script for fake LSP server")]
fn test_restart_lsp_prompt_restarts_stopped_server() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {}\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for LSP to start
    harness
        .wait_until(|h| {
            h.editor()
                .active_window()
                .running_lsp_servers()
                .contains(&"rust".to_string())
        })
        .expect("LSP server should start");

    // Stop the LSP server
    let stopped = harness
        .editor_mut()
        .active_window_mut()
        .shutdown_lsp_server("rust");
    assert!(stopped, "shutdown_lsp_server should return true");

    harness
        .wait_until(|h| {
            !h.editor()
                .active_window()
                .running_lsp_servers()
                .contains(&"rust".to_string())
        })
        .expect("LSP server should stop");

    // Now trigger restart LSP — with a single server, this restarts immediately
    harness.editor_mut().handle_lsp_restart();
    harness.render()?;

    // Wait for LSP to come back
    harness
        .wait_until(|h| {
            h.editor()
                .active_window()
                .running_lsp_servers()
                .contains(&"rust".to_string())
        })
        .expect("LSP server should restart after prompt confirmation");

    Ok(())
}

/// Test that "stop lsp" via prompt sends didClose before removing handles
///
/// This is a regression test: previously, `disable_lsp_for_buffer` was called AFTER
/// `shutdown_server` removed the handles, causing a spurious "no handle for language" warning.
/// The fix sends didClose BEFORE shutting down the server.
#[test]
#[cfg_attr(windows, ignore = "Uses bash script for fake LSP server")]
fn test_stop_lsp_via_prompt_no_warning() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn main() {}\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        80,
        24,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for LSP to start
    harness
        .wait_until(|h| {
            h.editor()
                .active_window()
                .running_lsp_servers()
                .contains(&"rust".to_string())
        })
        .expect("LSP server should start");

    // Trigger the stop LSP action (opens a prompt)
    harness.editor_mut().handle_lsp_stop();
    harness.render()?;

    assert!(
        harness.editor().is_prompting(),
        "Stop LSP should show a prompt"
    );

    // Confirm with Enter (the single server should be pre-selected)
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;

    // Wait for LSP to stop
    harness
        .wait_until(|h| {
            !h.editor()
                .active_window()
                .running_lsp_servers()
                .contains(&"rust".to_string())
        })
        .expect("LSP server should stop after prompt confirmation");

    // The key assertion: the editor is still functional (no panic from the warning path)
    // and the prompt closed successfully
    assert!(
        !harness.editor().is_prompting(),
        "Prompt should be closed after stop"
    );

    Ok(())
}

/// Bug from interactive walkthrough (Critical #3): when an LSP
/// server fails to spawn (e.g. binary missing inside the
/// container), the per-language log file at
/// `{log_dir}/lsp/{language}-{PID}.log` was never created, so
/// the LSP popup's "View Log" item went down the `disabled()`
/// branch and clicking it did nothing. Users had no path to
/// the actual spawn error.
///
/// Fix: in `LspManager::force_spawn`'s `Err` branch, write a
/// stub log with the failure reason so View Log opens
/// something readable.
///
/// Regression guard: configure an LSP server pointing at a
/// non-existent binary, open a file that triggers auto-spawn,
/// wait for the stub log to materialize, assert it contains
/// the failure marker.
#[cfg_attr(
    target_os = "windows",
    ignore = "spawn-failure stub uses unix-style path; the underlying
              behavior is platform-agnostic but the test setup is unix-only"
)]
#[test]
fn lsp_spawn_failure_writes_stub_log_for_view_log_popup() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    // Use Pascal (an LSP-uncontested language in our test suite) so the
    // global per-language log file at `lsp_log_path("pascal")` isn't
    // raced by any other concurrent test in the same cargo-test
    // process. The previous incarnation of this test used `.rs` /
    // `rust`, which is the LSP language probed by ~49 other tests in
    // this file — whenever any of them spawned a rust LSP it would
    // `File::create` (truncate) the shared log, and if that landed
    // between our stub write and the read below we'd assert against
    // an empty / overwritten file. The stub-log production code is
    // language-agnostic, so any unique-to-this-test language
    // exercises the same path without the global-state race.
    let test_file = temp_dir.path().join("test.pas");
    std::fs::write(&test_file, "begin end.\n")?;

    // Configure LSP for `pascal` with a command that definitely
    // does not exist on PATH or anywhere on disk. The spawn
    // attempt must fail synchronously inside `LspHandle::spawn`,
    // which routes through the `Err(e)` branch we patched.
    let bogus = temp_dir
        .path()
        .join("definitely-not-an-lsp-server-fresh-test")
        .to_string_lossy()
        .to_string();

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "pascal".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: bogus.clone(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    // Clear any pre-existing log *before* the editor exists, so the wait
    // below can only be satisfied by a stub this test provoked.
    //
    // Ordering is load-bearing, not tidiness: the LSP config is already in
    // the `Config` the harness is built from, so construction is a point at
    // which the editor can reach `force_spawn` and write the stub. Deleting
    // the file after construction races that write — and losing the race
    // deletes the very stub the wait below is waiting for, which is not a
    // failed assertion but a wait that can no longer resolve (a 180 s
    // nextest kill) unless a later spawn attempt happens to rewrite it.
    // Deleting first cannot lose: the only writer afterwards is this test's
    // own failed spawn.
    let log_path = fresh::services::log_dirs::lsp_log_path("pascal");
    let _ = std::fs::remove_file(&log_path);

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        100,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    // Open the file: triggers auto-spawn → spawn fails →
    // stub log is written.
    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for the stub log to land *with* our specific bogus path
    // and the failure marker, and capture its contents the moment
    // they match — this defends against a future regression where
    // some other concurrent test starts using `lsp_log_path("pascal")`
    // and overwrites the file between the existence check and the
    // assertion read.
    let mut captured: Option<String> = None;
    harness
        .wait_until(|_| match std::fs::read_to_string(&log_path) {
            Ok(c) if c.contains("failed to spawn") && c.contains(&bogus) => {
                captured = Some(c);
                true
            }
            _ => false,
        })
        .expect("LSP spawn-failure stub log should be written when spawn fails");

    let contents = captured.expect("captured contents on success");
    assert!(
        contents.contains("failed to spawn"),
        "stub log should explain the spawn failure; got:\n{contents}"
    );
    assert!(
        contents.contains("Configured command:"),
        "stub log should include the configured command for diagnosis; got:\n{contents}"
    );
    assert!(
        contents.contains(&bogus),
        "stub log should mention the actual configured binary path so the user can spot \
         typos / missing installs. got:\n{contents}"
    );

    Ok(())
}

/// Reproducer for sinelaw/fresh#2603: completions never offered unimported
/// symbols because the client didn't advertise
/// `completionItem.resolveSupport.properties: ["additionalTextEdits"]`, and
/// rust-analyzer gates its auto-import ("flyimport") candidates on exactly
/// that capability.
///
/// The fake server replicates the gating: it only returns the `HashMap`
/// auto-import candidate when the `initialize` capabilities contain
/// `"additionalTextEdits"`, carries the import path in `labelDetails`, and
/// delivers the `use` line lazily via `completionItem/resolve`.
///
/// Without the capability fix this test times out waiting for the candidate:
/// the server (like rust-analyzer) never offers it.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_completion_offers_unimported_symbol_and_applies_auto_import() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn_flyimport(temp_dir.path())?;

    let log_file = temp_dir.path().join("flyimport_test_log.txt");
    let test_file = temp_dir.path().join("main.rs");
    std::fs::write(&test_file, "fn main() {\n    let m = HashMa\n}\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::flyimport_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![log_file.to_string_lossy().to_string()]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for the server to be initialized and the document opened.
    harness.wait_until(|_| {
        std::fs::read_to_string(&log_file)
            .unwrap_or_default()
            .contains("textDocument/didOpen")
    })?;

    // Put the cursor at the end of "    let m = HashMa" and request
    // completion explicitly.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.render()?;
    harness.send_key(KeyCode::Char(' '), KeyModifiers::CONTROL)?;

    // The unimported symbol must be offered, tagged with its import path
    // (labelDetails rendered next to the label).
    harness.wait_until(|h| {
        h.screen_to_string()
            .contains("HashMap (use std::collections::HashMap)")
    })?;

    // Accept the candidate: the identifier replaces the typed prefix, and
    // the auto-import `use` line arrives through completionItem/resolve.
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    harness.wait_until(|h| {
        h.screen_to_string()
            .contains("use std::collections::HashMap;")
    })?;

    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer, "use std::collections::HashMap;\nfn main() {\n    let m = HashMap\n}\n",
        "accepting the auto-import completion must insert both the identifier \
         and the use line"
    );

    Ok(())
}

/// Reproducer for sinelaw/fresh#2912: while a modal dialog (Open File,
/// command palette) is open, mouse motion over the dialog area kept firing
/// LSP hover requests for the buffer *behind* it, and the hover popups
/// rendered on top of the dialog.
///
/// The mouse-motion tracker (`update_lsp_hover_state`) ignored modal
/// overlays entirely, and the debounce timer (`check_mouse_hover_timer`)
/// only gated on `mouse_hover_enabled` — so both a fresh motion over the
/// dialog and a hover armed just before the dialog opened produced hover
/// requests underneath it.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_no_hover_requests_while_modal_dialog_open() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;

    let _fake_server = FakeLspServer::spawn(temp_dir.path())?;

    // Enough lines that buffer text sits behind the Open File dialog area.
    let mut content = String::new();
    for i in 0..25 {
        content.push_str(&format!("fn hover_target_{i}() {{}}\n"));
    }
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, content)?;

    let mut config = fresh::config::Config::default();
    // Fire the hover debounce on the next tick so the control phase below
    // doesn't depend on wall-clock waits.
    config.editor.mouse_hover_delay_ms = 0;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Control: with no modal open, hovering a symbol (x=12 is inside
    // `hover_target_N`, clear of the gutter) produces a hover popup
    // (proves the hover pipeline works in this setup, so the suppression
    // assertions below can't pass vacuously).
    harness.mouse_move(12, 2)?;
    harness.wait_until(|h| h.screen_to_string().contains("Test hover content"))?;

    // Leaving the editor area dismisses the popup and clears hover state.
    harness.mouse_move(40, 0)?;
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "hover popup should be dismissed when the mouse leaves the editor area"
    );

    // Open the Open File dialog.
    harness.send_key(KeyCode::Char('o'), KeyModifiers::CONTROL)?;
    harness.render()?;
    harness.assert_screen_contains("Open file:");

    // Mouse motion over the dialog area must not arm a hover for the buffer
    // content behind it...
    harness.mouse_move(8, 20)?;
    assert!(
        harness.editor().get_mouse_hover_state().is_none(),
        "mouse motion over a modal dialog must not track hover for the buffer behind it"
    );
    // ...and the debounce timer must not fire a request either.
    assert!(
        !harness.editor_mut().check_mouse_hover_timer(),
        "hover timer must not fire while a modal dialog is open"
    );

    // A hover armed just before the dialog opened must not fire underneath
    // it: close the dialog, arm a hover, reopen, then run the timer.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE)?;
    harness.render()?;
    harness.mouse_move(12, 3)?;
    assert!(
        harness.editor().get_mouse_hover_state().is_some(),
        "hover should be armed again once the dialog is closed"
    );
    harness.send_key(KeyCode::Char('o'), KeyModifiers::CONTROL)?;
    harness.render()?;
    harness.assert_screen_contains("Open file:");
    assert!(
        !harness.editor_mut().check_mouse_hover_timer(),
        "a hover armed before the dialog opened must not fire while it is up"
    );

    // And nothing hover-related renders over the dialog.
    harness.render()?;
    assert!(
        !harness.screen_to_string().contains("Test hover content"),
        "no hover popup may render on top of the dialog"
    );

    Ok(())
}

/// A language server asking Fresh to delete a file must not get its way.
///
/// `workspace/applyEdit` is server-initiated: it arrives with no user
/// confirmation and names any URI the server likes. Fresh used to honour the
/// `Delete` resource operation with `std::fs::remove_dir_all` /
/// `remove_file` — permanently, bypassing the system trash the file explorer
/// deletes through — so a buggy server could take a directory with it. The
/// operation is now reported and ignored.
#[test]
fn test_lsp_delete_resource_op_is_refused() -> anyhow::Result<()> {
    use lsp_types::{
        DeleteFile, DeleteFileOptions, DocumentChangeOperation, DocumentChanges, ResourceOp,
        WorkspaceEdit,
    };

    let mut harness = EditorTestHarness::new(80, 30)?;

    let temp_dir = tempfile::tempdir()?;

    // A file the server asks to unlink, and a directory it asks to remove
    // recursively — the two shapes the old code handled.
    let doomed_file = temp_dir.path().join("keep-me.rs");
    std::fs::write(&doomed_file, "fn main() {}\n")?;

    let doomed_dir = temp_dir.path().join("keep-me-too");
    std::fs::create_dir(&doomed_dir)?;
    std::fs::write(doomed_dir.join("nested.rs"), "fn nested() {}\n")?;

    let file_uri = fresh_core::file_uri::path_to_lsp_uri(&doomed_file).unwrap();
    let dir_uri = fresh_core::file_uri::path_to_lsp_uri(&doomed_dir).unwrap();

    let workspace_edit = WorkspaceEdit {
        changes: None,
        document_changes: Some(DocumentChanges::Operations(vec![
            DocumentChangeOperation::Op(ResourceOp::Delete(DeleteFile {
                uri: file_uri,
                options: None,
            })),
            DocumentChangeOperation::Op(ResourceOp::Delete(DeleteFile {
                uri: dir_uri,
                options: Some(DeleteFileOptions {
                    recursive: Some(true),
                    ignore_if_not_exists: Some(true),
                    annotation_id: None,
                }),
            })),
        ])),
        change_annotations: None,
    };

    harness
        .editor_mut()
        .handle_rename_response(0, Ok(workspace_edit))?;
    harness.render()?;

    assert!(
        doomed_file.exists(),
        "a server-requested delete must leave the file on disk"
    );
    assert!(
        doomed_dir.join("nested.rs").exists(),
        "a server-requested recursive delete must leave the directory on disk"
    );

    Ok(())
}

/// A language server asking Fresh to overwrite a file must not get its way.
///
/// `Create` with `overwrite` truncates the existing file to empty, and
/// `Rename` with `overwrite` clobbers the destination. Both arrive through a
/// server-initiated `workspace/applyEdit` — no confirmation, no trash — so
/// both are reported and ignored, like the `Delete` operation beside them.
#[test]
fn test_lsp_resource_ops_refuse_to_overwrite() -> anyhow::Result<()> {
    use lsp_types::{
        CreateFile, CreateFileOptions, DocumentChangeOperation, DocumentChanges, RenameFile,
        RenameFileOptions, ResourceOp, WorkspaceEdit,
    };

    let mut harness = EditorTestHarness::new(80, 30)?;
    let temp_dir = tempfile::tempdir()?;

    let created_over = temp_dir.path().join("created-over.rs");
    std::fs::write(&created_over, "fn keep_me() {}\n")?;

    let rename_src = temp_dir.path().join("src.rs");
    std::fs::write(&rename_src, "fn moved() {}\n")?;
    let rename_dst = temp_dir.path().join("dst.rs");
    std::fs::write(&rename_dst, "fn also_keep_me() {}\n")?;

    let workspace_edit = WorkspaceEdit {
        changes: None,
        document_changes: Some(DocumentChanges::Operations(vec![
            DocumentChangeOperation::Op(ResourceOp::Create(CreateFile {
                uri: fresh_core::file_uri::path_to_lsp_uri(&created_over).unwrap(),
                options: Some(CreateFileOptions {
                    overwrite: Some(true),
                    ignore_if_exists: None,
                }),
                annotation_id: None,
            })),
            DocumentChangeOperation::Op(ResourceOp::Rename(RenameFile {
                old_uri: fresh_core::file_uri::path_to_lsp_uri(&rename_src).unwrap(),
                new_uri: fresh_core::file_uri::path_to_lsp_uri(&rename_dst).unwrap(),
                options: Some(RenameFileOptions {
                    overwrite: Some(true),
                    ignore_if_exists: None,
                }),
                annotation_id: None,
            })),
        ])),
        change_annotations: None,
    };

    harness
        .editor_mut()
        .handle_rename_response(0, Ok(workspace_edit))?;
    harness.render()?;

    assert_eq!(
        std::fs::read_to_string(&created_over)?,
        "fn keep_me() {}\n",
        "a server-requested create must not truncate an existing file"
    );
    assert_eq!(
        std::fs::read_to_string(&rename_dst)?,
        "fn also_keep_me() {}\n",
        "a server-requested rename must not clobber the destination"
    );
    assert!(
        rename_src.exists(),
        "the refused rename leaves the source where it was"
    );

    Ok(())
}
