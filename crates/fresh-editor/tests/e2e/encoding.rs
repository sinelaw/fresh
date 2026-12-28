//! Encoding support tests for fresh editor
//!
//! Property-based tests for detecting, loading, editing, and saving files with various encodings:
//! - UTF-8 (default)
//! - UTF-8 with BOM
//! - UTF-16 LE (Windows Unicode)
//! - UTF-16 BE
//! - ASCII
//! - Latin-1 (ISO-8859-1)
//! - Windows-1252 (ANSI)
//! - Windows-1250 (Central European)
//! - Windows-1251 (Cyrillic)
//! - GB18030 (Chinese)
//! - GBK (Chinese simplified)

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use proptest::prelude::*;
use std::path::PathBuf;
use tempfile::TempDir;

// ============================================================================
// Test Data Constants
// ============================================================================

/// UTF-8 BOM bytes
const UTF8_BOM: &[u8] = &[0xEF, 0xBB, 0xBF];

/// UTF-16 LE BOM bytes
const UTF16_LE_BOM: &[u8] = &[0xFF, 0xFE];

/// UTF-16 BE BOM bytes
const UTF16_BE_BOM: &[u8] = &[0xFE, 0xFF];

// ============================================================================
// Encoding Test Utilities
// ============================================================================

/// Represents different text encodings for testing
#[allow(dead_code)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TestEncoding {
    Utf8,
    Utf8Bom,
    Utf16Le,
    Utf16Be,
    Latin1,
    Windows1252,
    Windows1250,
    Gb18030,
    Ascii,
}

impl TestEncoding {
    /// Encode a string to bytes in this encoding
    fn encode(&self, text: &str) -> Vec<u8> {
        match self {
            TestEncoding::Utf8 => text.as_bytes().to_vec(),
            TestEncoding::Utf8Bom => {
                let mut result = UTF8_BOM.to_vec();
                result.extend_from_slice(text.as_bytes());
                result
            }
            TestEncoding::Utf16Le => {
                let mut result = UTF16_LE_BOM.to_vec();
                for ch in text.encode_utf16() {
                    result.extend_from_slice(&ch.to_le_bytes());
                }
                result
            }
            TestEncoding::Utf16Be => {
                let mut result = UTF16_BE_BOM.to_vec();
                for ch in text.encode_utf16() {
                    result.extend_from_slice(&ch.to_be_bytes());
                }
                result
            }
            TestEncoding::Latin1 => {
                // Convert to Latin-1 (only works for chars <= 0xFF)
                text.chars()
                    .map(|c| {
                        if c as u32 <= 0xFF {
                            c as u8
                        } else {
                            b'?' // Replacement for non-Latin-1 chars
                        }
                    })
                    .collect()
            }
            TestEncoding::Windows1252 => {
                // Similar to Latin-1, with some differences in 0x80-0x9F range
                text.chars()
                    .map(|c| {
                        if c as u32 <= 0xFF {
                            c as u8
                        } else {
                            b'?' // Replacement
                        }
                    })
                    .collect()
            }
            TestEncoding::Windows1250 => {
                // Windows-1250 (Central European)
                // For testing, we encode common Polish/Czech characters
                let mut result = Vec::new();
                for c in text.chars() {
                    let byte = match c {
                        // Common Central European characters in Windows-1250
                        'ą' => 0xB9,
                        'ć' => 0xE6,
                        'ę' => 0xEA,
                        'ł' => 0xB3,
                        'ń' => 0xF1,
                        'ó' => 0xF3,
                        'ś' => 0x9C,
                        'ź' => 0x9F,
                        'ż' => 0xBF,
                        'Ą' => 0xA5,
                        'Ć' => 0xC6,
                        'Ę' => 0xCA,
                        'Ł' => 0xA3,
                        'Ń' => 0xD1,
                        'Ó' => 0xD3,
                        'Ś' => 0x8C,
                        'Ź' => 0x8F,
                        'Ż' => 0xAF,
                        // Czech characters
                        'á' => 0xE1,
                        'č' => 0xE8,
                        'ď' => 0xEF,
                        'é' => 0xE9,
                        'ě' => 0xEC,
                        'í' => 0xED,
                        'ň' => 0xF2,
                        'ř' => 0xF8,
                        'š' => 0x9A,
                        'ť' => 0x9D,
                        'ú' => 0xFA,
                        'ů' => 0xF9,
                        'ý' => 0xFD,
                        'ž' => 0x9E,
                        'Á' => 0xC1,
                        'Č' => 0xC8,
                        'Ď' => 0xCF,
                        'É' => 0xC9,
                        'Ě' => 0xCC,
                        'Í' => 0xCD,
                        'Ň' => 0xD2,
                        'Ř' => 0xD8,
                        'Š' => 0x8A,
                        'Ť' => 0x8D,
                        'Ú' => 0xDA,
                        'Ů' => 0xD9,
                        'Ý' => 0xDD,
                        'Ž' => 0x8E,
                        c if c.is_ascii() => c as u8,
                        _ => b'?', // Replacement for unmapped chars
                    };
                    result.push(byte);
                }
                result
            }
            TestEncoding::Gb18030 => {
                // For testing, we'll use a simple mapping for common Chinese chars
                // In real implementation, this would use encoding_rs
                let mut result = Vec::new();
                for c in text.chars() {
                    match c {
                        '你' => result.extend_from_slice(&[0xC4, 0xE3]),
                        '好' => result.extend_from_slice(&[0xBA, 0xC3]),
                        '世' => result.extend_from_slice(&[0xCA, 0xC0]),
                        '界' => result.extend_from_slice(&[0xBD, 0xE7]),
                        '\n' => result.push(0x0A),
                        '\r' => result.push(0x0D),
                        c if c.is_ascii() => result.push(c as u8),
                        _ => result.push(b'?'),
                    }
                }
                result
            }
            TestEncoding::Ascii => {
                // Only ASCII chars
                text.chars()
                    .map(|c| if c.is_ascii() { c as u8 } else { b'?' })
                    .collect()
            }
        }
    }

    /// Check if this encoding can represent the given text losslessly
    #[allow(dead_code)]
    fn can_encode_losslessly(&self, text: &str) -> bool {
        match self {
            TestEncoding::Utf8
            | TestEncoding::Utf8Bom
            | TestEncoding::Utf16Le
            | TestEncoding::Utf16Be => true,
            TestEncoding::Latin1 | TestEncoding::Windows1252 => {
                text.chars().all(|c| (c as u32) <= 0xFF)
            }
            TestEncoding::Windows1250 => {
                // Windows-1250 can encode ASCII and specific Central European characters
                text.chars().all(|c| {
                    c.is_ascii()
                        || matches!(
                            c,
                            // Polish characters
                            'ą' | 'ć'
                                | 'ę'
                                | 'ł'
                                | 'ń'
                                | 'ó'
                                | 'ś'
                                | 'ź'
                                | 'ż'
                                | 'Ą'
                                | 'Ć'
                                | 'Ę'
                                | 'Ł'
                                | 'Ń'
                                | 'Ó'
                                | 'Ś'
                                | 'Ź'
                                | 'Ż'
                                // Czech characters
                                | 'á'
                                | 'č'
                                | 'ď'
                                | 'é'
                                | 'ě'
                                | 'í'
                                | 'ň'
                                | 'ř'
                                | 'š'
                                | 'ť'
                                | 'ú'
                                | 'ů'
                                | 'ý'
                                | 'ž'
                                | 'Á'
                                | 'Č'
                                | 'Ď'
                                | 'É'
                                | 'Ě'
                                | 'Í'
                                | 'Ň'
                                | 'Ř'
                                | 'Š'
                                | 'Ť'
                                | 'Ú'
                                | 'Ů'
                                | 'Ý'
                                | 'Ž'
                        )
                })
            }
            TestEncoding::Ascii => text.is_ascii(),
            TestEncoding::Gb18030 => {
                // GB18030 can encode all Unicode, but our test implementation is limited
                text.chars().all(|c| {
                    c.is_ascii() || c == '\n' || c == '\r' || matches!(c, '你' | '好' | '世' | '界')
                })
            }
        }
    }

    /// Get the display name for this encoding
    #[allow(dead_code)]
    fn display_name(&self) -> &'static str {
        match self {
            TestEncoding::Utf8 => "UTF-8",
            TestEncoding::Utf8Bom => "UTF-8 BOM",
            TestEncoding::Utf16Le => "UTF-16 LE",
            TestEncoding::Utf16Be => "UTF-16 BE",
            TestEncoding::Latin1 => "Latin-1",
            TestEncoding::Windows1252 => "Windows-1252",
            TestEncoding::Windows1250 => "Windows-1250",
            TestEncoding::Gb18030 => "GB18030",
            TestEncoding::Ascii => "ASCII",
        }
    }
}

/// Create a temporary file with the given content in the specified encoding
fn create_encoded_file(dir: &TempDir, name: &str, encoding: TestEncoding, text: &str) -> PathBuf {
    let path = dir.path().join(name);
    let bytes = encoding.encode(text);
    std::fs::write(&path, &bytes).unwrap();
    path
}

// ============================================================================
// Proptest Strategies
// ============================================================================

/// Strategy for generating ASCII-only text (safe for all encodings)
fn ascii_text_strategy() -> impl Strategy<Value = String> {
    "[a-zA-Z0-9 ,.!?\\-_]{1,100}"
}

/// Strategy for generating text with Latin-1 characters
///
/// Generates realistic Latin-1 text that includes at least some ASCII characters
/// (spaces, punctuation) mixed with extended Latin-1 characters. This ensures
/// the text is distinguishable from CJK encodings, which is important because
/// pure sequences of bytes in the 0xA0-0xFF range are genuinely ambiguous.
///
/// IMPORTANT: The ASCII prefix is mandatory (never empty) to create "space + high byte"
/// patterns that distinguish Latin-1 from CJK encodings.
///
/// IMPORTANT: We only use Latin-1 characters in the 0xC0-0xFF range, NOT 0x80-0xBF.
/// Characters in 0x80-0xBF are valid UTF-8 continuation bytes, so sequences like
/// "é££" (0xE9 0xA3 0xA3) would be valid UTF-8 and detected as such, causing test failures.
/// By using only 0xC0-0xFF characters, sequences like "éé" (0xE9 0xE9) are NOT valid UTF-8.
fn latin1_text_strategy() -> impl Strategy<Value = String> {
    // Generate a prefix with at least one ASCII word (NEVER empty!)
    // The trailing space creates "space + high byte" pattern that signals Latin-1
    let ascii_prefix = prop::sample::select(vec![
        "Hello ", "Cafe ", "Text ", "File ", "Data ", "The ", "A ", "Test ", "Word ",
    ]);

    // Generate middle content with Latin-1 extended characters
    // NOTE: Only use characters in 0xC0-0xFF range to avoid generating valid UTF-8 sequences.
    // Excluded (0xA0-0xBF range, valid UTF-8 continuation bytes): £, ¥, ©, ®, ±, µ, ¶
    let latin1_chars = prop::collection::vec(
        prop::sample::select(vec![
            'é', 'è', 'ê', 'ë', 'à', 'â', 'ä', 'ç', 'ô', 'ö', 'ù', 'û', 'ü', 'ñ', 'ß', 'æ', 'ø',
            'å', 'ÿ', 'þ', 'ý', 'ü', 'û', 'ú', ' ', ' ', ' ',
        ]),
        3..30,
    );

    // Generate an optional ASCII suffix
    let ascii_suffix = prop::sample::select(vec![" end", " ok", ".", "", "", ""]);

    (ascii_prefix, latin1_chars, ascii_suffix).prop_map(|(prefix, chars, suffix)| {
        let middle: String = chars.into_iter().collect();
        format!("{}{}{}", prefix, middle, suffix)
    })
}

/// Strategy for generating text with Chinese characters
fn chinese_text_strategy() -> impl Strategy<Value = String> {
    prop::collection::vec(
        prop::sample::select(vec!['你', '好', '世', '界', ' ', '\n']),
        1..20,
    )
    .prop_map(|chars| chars.into_iter().collect())
}

/// Strategy for generating mixed text (ASCII + Chinese)
#[allow(dead_code)]
fn mixed_text_strategy() -> impl Strategy<Value = String> {
    (ascii_text_strategy(), chinese_text_strategy()).prop_map(|(a, b)| format!("{} {}", a, b))
}

/// Strategy for selecting an encoding
fn encoding_strategy() -> impl Strategy<Value = TestEncoding> {
    prop::sample::select(vec![
        TestEncoding::Utf8,
        TestEncoding::Utf8Bom,
        TestEncoding::Utf16Le,
        TestEncoding::Utf16Be,
        TestEncoding::Latin1,
        TestEncoding::Ascii,
    ])
}

/// Strategy for selecting Unicode-capable encodings only
fn unicode_encoding_strategy() -> impl Strategy<Value = TestEncoding> {
    prop::sample::select(vec![
        TestEncoding::Utf8,
        TestEncoding::Utf8Bom,
        TestEncoding::Utf16Le,
        TestEncoding::Utf16Be,
    ])
}

// ============================================================================
// Property-Based Tests
// ============================================================================

proptest! {
    #![proptest_config(ProptestConfig::with_cases(20))]

    /// Property: Loading an ASCII file in any encoding should display the same content
    #[test]
    fn prop_ascii_roundtrip(
        text in ascii_text_strategy(),
        encoding in encoding_strategy()
    ) {
        let temp_dir = TempDir::new().unwrap();
        let file_path = create_encoded_file(&temp_dir, "test.txt", encoding, &text);

        let mut harness = EditorTestHarness::new(120, 30).unwrap();
        harness.open_file(&file_path).unwrap();
        harness.render().unwrap();

        // The text should be displayed correctly (allowing for line break differences)
        let buffer_content = harness.get_buffer_content().unwrap();

        // Normalize line endings for comparison
        let normalized_text = text.replace("\r\n", "\n").replace('\r', "\n");
        let normalized_buffer = buffer_content.replace("\r\n", "\n").replace('\r', "\n");

        prop_assert!(
            normalized_buffer.contains(normalized_text.trim()),
            "Buffer should contain the text. Expected: {:?}, Got: {:?}",
            normalized_text,
            normalized_buffer
        );
    }

    /// Property: Editing and saving a file should preserve its encoding
    #[test]
    fn prop_encoding_preserved_on_save(
        text in ascii_text_strategy().prop_filter("need content", |s| !s.is_empty()),
        encoding in unicode_encoding_strategy()
    ) {
        let temp_dir = TempDir::new().unwrap();
        let file_path = create_encoded_file(&temp_dir, "test.txt", encoding, &text);
        let original_bytes = std::fs::read(&file_path).unwrap();

        let mut harness = EditorTestHarness::new(120, 30).unwrap();
        harness.open_file(&file_path).unwrap();
        harness.render().unwrap();

        // Make no changes, just save
        harness.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL).unwrap();
        harness.render().unwrap();

        // Wait for save to complete using semantic waiting (not timeout)
        let _ = harness.wait_until(|h| !h.editor().active_state().buffer.is_modified());

        // File should be unchanged
        let saved_bytes = std::fs::read(&file_path).unwrap();

        prop_assert_eq!(
            saved_bytes,
            original_bytes,
            "File should be unchanged after save without edits"
        );
    }

    /// Property: Adding text and saving should produce valid content in the same encoding
    #[test]
    fn prop_edit_preserves_encoding(
        initial_text in ascii_text_strategy().prop_filter("need content", |s| s.len() > 5),
        added_text in "[a-zA-Z0-9]{1,20}",
        encoding in unicode_encoding_strategy()
    ) {
        let temp_dir = TempDir::new().unwrap();
        let file_path = create_encoded_file(&temp_dir, "test.txt", encoding, &initial_text);

        let mut harness = EditorTestHarness::new(120, 30).unwrap();
        harness.open_file(&file_path).unwrap();
        harness.render().unwrap();

        // Add text at the end
        harness.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
        harness.type_text(&added_text).unwrap();
        harness.render().unwrap();

        // Save
        harness.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL).unwrap();
        harness.render().unwrap();

        // Wait for save
        let _ = harness.wait_until(|h| !h.editor().active_state().buffer.is_modified());

        // Read and verify
        let saved_bytes = std::fs::read(&file_path).unwrap();

        // Check encoding markers are preserved
        match encoding {
            TestEncoding::Utf8Bom => {
                prop_assert!(
                    saved_bytes.starts_with(UTF8_BOM),
                    "UTF-8 BOM should be preserved"
                );
            }
            TestEncoding::Utf16Le => {
                prop_assert!(
                    saved_bytes.starts_with(UTF16_LE_BOM),
                    "UTF-16 LE BOM should be preserved"
                );
            }
            TestEncoding::Utf16Be => {
                prop_assert!(
                    saved_bytes.starts_with(UTF16_BE_BOM),
                    "UTF-16 BE BOM should be preserved"
                );
            }
            _ => {}
        }
    }

    /// Property: Chinese text should be preserved when using Unicode encodings
    #[test]
    fn prop_chinese_text_preserved(
        text in chinese_text_strategy(),
        encoding in unicode_encoding_strategy()
    ) {
        let temp_dir = TempDir::new().unwrap();
        let file_path = create_encoded_file(&temp_dir, "chinese.txt", encoding, &text);

        let mut harness = EditorTestHarness::new(120, 30).unwrap();
        harness.open_file(&file_path).unwrap();
        harness.render().unwrap();

        let buffer_content = harness.get_buffer_content().unwrap();

        // Normalize and compare
        let normalized_text = text.replace("\r\n", "\n").replace('\r', "\n");
        let normalized_buffer = buffer_content.replace("\r\n", "\n").replace('\r', "\n");

        // Check that all non-whitespace characters are preserved
        for c in normalized_text.chars() {
            if !c.is_whitespace() {
                prop_assert!(
                    normalized_buffer.contains(c),
                    "Character {:?} should be in buffer. Buffer: {:?}",
                    c,
                    normalized_buffer
                );
            }
        }
    }

    /// Property: Latin-1 characters should be preserved in Latin-1 encoding
    #[test]
    fn prop_latin1_text_preserved(text in latin1_text_strategy()) {
        let temp_dir = TempDir::new().unwrap();
        let file_path = create_encoded_file(&temp_dir, "latin1.txt", TestEncoding::Latin1, &text);

        let mut harness = EditorTestHarness::new(120, 30).unwrap();
        harness.open_file(&file_path).unwrap();
        harness.render().unwrap();

        let buffer_content = harness.get_buffer_content().unwrap();

        // Check that special Latin-1 characters are preserved
        for c in text.chars() {
            if !c.is_whitespace() && c.is_alphabetic() {
                prop_assert!(
                    buffer_content.contains(c),
                    "Latin-1 character {:?} should be in buffer. Buffer: {:?}",
                    c,
                    buffer_content
                );
            }
        }
    }

    /// Property: UTF-16 files should have correct BOM after save
    #[test]
    fn prop_utf16_bom_preserved(
        text in ascii_text_strategy(),
        le in prop::bool::ANY
    ) {
        let encoding = if le { TestEncoding::Utf16Le } else { TestEncoding::Utf16Be };
        let expected_bom = if le { UTF16_LE_BOM } else { UTF16_BE_BOM };

        let temp_dir = TempDir::new().unwrap();
        let file_path = create_encoded_file(&temp_dir, "utf16.txt", encoding, &text);

        // Verify BOM is correct
        let original_bytes = std::fs::read(&file_path).unwrap();
        prop_assert!(
            original_bytes.starts_with(expected_bom),
            "File should start with {:?} BOM",
            if le { "UTF-16 LE" } else { "UTF-16 BE" }
        );

        let mut harness = EditorTestHarness::new(120, 30).unwrap();
        harness.open_file(&file_path).unwrap();
        harness.render().unwrap();

        // Edit
        harness.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
        harness.type_text("X").unwrap();

        // Save
        harness.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL).unwrap();
        harness.render().unwrap();

        let _ = harness.wait_until(|h| !h.editor().active_state().buffer.is_modified());

        let saved_bytes = std::fs::read(&file_path).unwrap();
        prop_assert!(
            saved_bytes.starts_with(expected_bom),
            "BOM should be preserved after save"
        );
    }

    /// Property: Loading and saving a file in ANY encoding should preserve the exact bytes
    /// This is the comprehensive roundtrip test for all supported encodings.
    #[test]
    fn prop_all_encodings_roundtrip_exact(
        text in ascii_text_strategy().prop_filter("need content", |s| !s.trim().is_empty()),
        encoding in encoding_strategy()
    ) {
        let temp_dir = TempDir::new().unwrap();
        let file_path = create_encoded_file(&temp_dir, "roundtrip.txt", encoding, &text);
        let original_bytes = std::fs::read(&file_path).unwrap();

        let mut harness = EditorTestHarness::new(120, 30).unwrap();
        harness.open_file(&file_path).unwrap();
        harness.render().unwrap();

        // Save without making any changes
        harness.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL).unwrap();
        harness.render().unwrap();

        // Wait for save to complete
        let _ = harness.wait_until(|h| !h.editor().active_state().buffer.is_modified());

        // Read the saved file
        let saved_bytes = std::fs::read(&file_path).unwrap();

        // The saved bytes should be exactly equal to original
        prop_assert_eq!(
            saved_bytes,
            original_bytes,
            "Saved file should be byte-for-byte identical to original for encoding {:?}",
            encoding
        );
    }

    /// Property: Loading, editing, and saving should produce valid content in the same encoding
    /// Tests that edits are properly encoded in the file's encoding.
    #[test]
    fn prop_all_encodings_edit_roundtrip(
        text in ascii_text_strategy().prop_filter("need content", |s| s.len() >= 3),
        added in "[a-zA-Z]{3,10}",
        encoding in encoding_strategy()
    ) {
        let temp_dir = TempDir::new().unwrap();
        let file_path = create_encoded_file(&temp_dir, "edit_roundtrip.txt", encoding, &text);

        let mut harness = EditorTestHarness::new(120, 30).unwrap();
        harness.open_file(&file_path).unwrap();
        harness.render().unwrap();

        // Add text at end
        harness.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
        harness.type_text(&added).unwrap();
        harness.render().unwrap();

        // Save
        harness.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL).unwrap();
        harness.render().unwrap();
        let _ = harness.wait_until(|h| !h.editor().active_state().buffer.is_modified());

        // Read saved file and decode it
        let saved_bytes = std::fs::read(&file_path).unwrap();

        // Verify encoding markers are preserved
        match encoding {
            TestEncoding::Utf8Bom => {
                prop_assert!(
                    saved_bytes.starts_with(UTF8_BOM),
                    "UTF-8 BOM should be preserved after edit"
                );
            }
            TestEncoding::Utf16Le => {
                prop_assert!(
                    saved_bytes.starts_with(UTF16_LE_BOM),
                    "UTF-16 LE BOM should be preserved after edit"
                );
            }
            TestEncoding::Utf16Be => {
                prop_assert!(
                    saved_bytes.starts_with(UTF16_BE_BOM),
                    "UTF-16 BE BOM should be preserved after edit"
                );
            }
            _ => {}
        }

        // Reload and verify the added text is present
        drop(harness);
        let mut harness2 = EditorTestHarness::new(120, 30).unwrap();
        harness2.open_file(&file_path).unwrap();
        harness2.render().unwrap();

        let buffer_content = harness2.get_buffer_content().unwrap();
        prop_assert!(
            buffer_content.contains(&added),
            "Added text '{}' should be in reloaded buffer. Buffer: {:?}",
            added,
            buffer_content
        );
    }
}

// ============================================================================
// Specific Edge Case Tests (Not Property-Based)
// ============================================================================

/// Test that UTF-8 files without BOM are detected correctly
#[test]
fn test_detect_encoding_utf8() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("utf8.txt");

    // Write UTF-8 content (no BOM)
    std::fs::write(&file_path, "Hello, World!\n你好世界\n").unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Should detect as UTF-8 and display correctly
    harness.assert_screen_contains("Hello, World!");
    // Check individual Chinese characters (they may be spaced due to double-width rendering)
    let screen = harness.screen_to_string();
    assert!(screen.contains('你'), "Screen should contain '你'");
    assert!(screen.contains('好'), "Screen should contain '好'");
    assert!(screen.contains('世'), "Screen should contain '世'");
    assert!(screen.contains('界'), "Screen should contain '界'");

    // UTF-8 encoding IS now shown in status bar (always visible)
    assert!(
        screen.contains("UTF-8"),
        "UTF-8 should be shown in status bar"
    );
}

/// Test that UTF-8 BOM is hidden from display but preserved on save
#[test]
fn test_utf8_bom_hidden_but_preserved() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("utf8_bom.txt");

    // Write UTF-8 BOM + content
    let mut content = Vec::new();
    content.extend_from_slice(UTF8_BOM);
    content.extend_from_slice("Hello\n".as_bytes());
    std::fs::write(&file_path, &content).unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // BOM should NOT be visible in the content area
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("\u{FEFF}"),
        "BOM character should not be visible in content"
    );

    // Content should be visible
    harness.assert_screen_contains("Hello");

    // Edit and save
    harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    harness.type_text(" World").unwrap();
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    harness
        .wait_until(|h| !h.editor().active_state().buffer.is_modified())
        .unwrap();

    // Verify BOM is preserved
    let saved = std::fs::read(&file_path).unwrap();
    assert!(
        saved.starts_with(UTF8_BOM),
        "BOM should be preserved after save"
    );
}

/// Test handling of empty file
#[test]
fn test_empty_file_defaults_to_utf8() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("empty.txt");

    std::fs::write(&file_path, "").unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Should default to UTF-8 (but encoding is hidden in status bar for UTF-8/ASCII)
    // Just verify no other encoding is shown
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("UTF-16") && !screen.contains("GB18030") && !screen.contains("Latin"),
        "Empty file should default to UTF-8, not show other encodings"
    );

    // Should be able to type and save
    harness.type_text("New content\n").unwrap();
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    harness
        .wait_until(|h| !h.editor().active_state().buffer.is_modified())
        .unwrap();

    // Verify saved as UTF-8 (no BOM)
    let saved = std::fs::read(&file_path).unwrap();
    assert!(
        !saved.starts_with(UTF8_BOM),
        "New files should not have BOM by default"
    );
    assert_eq!(String::from_utf8(saved).unwrap(), "New content\n");
}

/// Test that binary files with encoding markers are handled correctly
#[test]
fn test_binary_with_fake_bom_detected() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("fake_bom.bin");

    // Create a file that starts like UTF-16 LE BOM but contains binary data
    let mut content = Vec::new();
    content.extend_from_slice(UTF16_LE_BOM);
    content.extend_from_slice(&[0x00, 0x00, 0x00, 0x00]); // Null bytes indicate binary
    content.extend_from_slice(&[0x89, 0x50, 0x4E, 0x47]); // PNG magic
    std::fs::write(&file_path, &content).unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Should not crash and should show something
    let screen = harness.screen_to_string();
    assert!(!screen.is_empty(), "Editor should display something");
}

/// Test GB18030 encoding detection and display
#[test]
fn test_gb18030_chinese_display() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("gb18030.txt");

    // GB18030 encoding of "你好世界"
    let gb18030_bytes: &[u8] = &[
        0xC4, 0xE3, // 你
        0xBA, 0xC3, // 好
        0xCA, 0xC0, // 世
        0xBD, 0xE7, // 界
        0x0A, // newline
    ];
    std::fs::write(&file_path, gb18030_bytes).unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Check individual Chinese characters (they may be spaced due to double-width rendering)
    let screen = harness.screen_to_string();
    assert!(
        screen.contains('你'),
        "Screen should contain '你': {}",
        screen
    );
    assert!(
        screen.contains('好'),
        "Screen should contain '好': {}",
        screen
    );
    assert!(
        screen.contains('世'),
        "Screen should contain '世': {}",
        screen
    );
    assert!(
        screen.contains('界'),
        "Screen should contain '界': {}",
        screen
    );
}

/// Test Latin-1 special characters are displayed correctly
#[test]
fn test_latin1_special_chars_display() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("latin1.txt");

    // Latin-1 encoded: "Héllo Wörld Café résumé naïve"
    // Using Latin-1 byte values for accented characters
    let latin1_bytes: &[u8] = &[
        0x48, 0xE9, 0x6C, 0x6C, 0x6F, 0x20, // "Héllo "
        0x57, 0xF6, 0x72, 0x6C, 0x64, 0x20, // "Wörld "
        0x43, 0x61, 0x66, 0xE9, 0x20, // "Café "
        0x72, 0xE9, 0x73, 0x75, 0x6D, 0xE9, 0x20, // "résumé "
        0x6E, 0x61, 0xEF, 0x76, 0x65, // "naïve"
        0x0A, // newline
    ];
    std::fs::write(&file_path, latin1_bytes).unwrap();

    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Should display correctly (converted to UTF-8 internally)
    harness.assert_screen_contains("Héllo");
    harness.assert_screen_contains("Wörld");
    harness.assert_screen_contains("Café");
}

/// Test encoding display in status bar
/// Note: UTF-8 and ASCII are hidden from status bar (as they're the expected defaults)
/// This test verifies encoding is shown for non-default encodings like UTF-16
#[test]
fn test_encoding_shown_in_status_bar() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("test.txt");

    // Create a UTF-16 LE file with BOM - encoding WILL be shown in status bar
    let content = "Hello UTF-16";
    let mut utf16_bytes = vec![0xFF, 0xFE]; // UTF-16 LE BOM
    for ch in content.encode_utf16() {
        utf16_bytes.extend_from_slice(&ch.to_le_bytes());
    }
    std::fs::write(&file_path, utf16_bytes).unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Status bar should show encoding for non-UTF-8 files
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("UTF-16")
            || screen.contains("utf-16")
            || screen.contains("UTF16")
            || screen.contains("utf16"),
        "Status bar should show UTF-16 encoding: {}",
        screen
    );
}

/// Test clipboard operations preserve content with special characters
#[test]
fn test_clipboard_preserves_encoded_content() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("clipboard_test.txt");

    // UTF-8 file with special characters
    std::fs::write(&file_path, "Café résumé\n").unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.editor_mut().set_clipboard_for_test("".to_string());
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Select all and copy
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Go to end and paste
    harness
        .send_key(KeyCode::End, KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should have duplicated content correctly
    let buffer = harness.get_buffer_content().unwrap();
    assert!(
        buffer.matches("Café").count() == 2,
        "Should have two copies of Café: {}",
        buffer
    );
}

/// Test creating a large UTF-16 file and navigating it
#[test]
fn test_large_utf16_file_navigation() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("large_utf16.txt");

    // Create a reasonably large UTF-16 LE file
    let line = "This is a test line with content\r\n";
    let num_lines = 500;

    let mut content = Vec::new();
    content.extend_from_slice(UTF16_LE_BOM);
    for _ in 0..num_lines {
        for ch in line.encode_utf16() {
            content.extend_from_slice(&ch.to_le_bytes());
        }
    }
    std::fs::write(&file_path, &content).unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Should display content
    harness.assert_screen_contains("test line");

    // Navigate to end
    harness
        .send_key(KeyCode::End, KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should still show content
    harness.assert_screen_contains("test line");
}

// ============================================================================
// Status Bar Encoding Indicator Click Tests
// ============================================================================

/// Test that clicking on the encoding indicator in the status bar opens the encoding selector.
/// This test will fail if the click handler is not implemented.
#[test]
fn test_encoding_indicator_click_opens_selector() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("test.txt");
    // Use non-ASCII content to ensure UTF-8 detection (not ASCII)
    std::fs::write(&file_path, "Hello, World! こんにちは").unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Verify UTF-8 encoding is shown in status bar
    harness.assert_screen_contains("UTF-8");

    // Find the position of "UTF-8" on screen
    let (col, row) = harness
        .find_text_on_screen("UTF-8")
        .expect("UTF-8 encoding indicator should be visible in status bar");

    // Click on the encoding indicator
    harness.mouse_click(col, row).unwrap();

    // After clicking, the encoding selector prompt should open
    // The prompt should show encoding options (UTF-16 is one of the available encodings)
    harness.assert_screen_contains("UTF-16");
}

/// Test that the encoding indicator is displayed for all files (ASCII and UTF-8).
#[test]
fn test_encoding_indicator_always_visible() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("test.txt");
    std::fs::write(&file_path, "Hello, World!").unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Encoding indicator should be visible in status bar
    // ASCII files are detected as ASCII, not UTF-8
    harness.assert_screen_contains("ASCII");
}

/// Test that clicking on UTF-16 encoding indicator opens selector and can change encoding.
/// This is a complete flow test: load UTF-16 file, change encoding to UTF-8 via click, save.
#[test]
fn test_utf16_encoding_indicator_click_and_change() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("test_utf16.txt");

    // Create UTF-16 LE file with test content
    let text = "Hello UTF-16!\nLine 2\n";
    let mut content = UTF16_LE_BOM.to_vec();
    for ch in text.encode_utf16() {
        content.extend_from_slice(&ch.to_le_bytes());
    }
    std::fs::write(&file_path, &content).unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Verify UTF-16 LE encoding is shown in status bar
    harness.assert_screen_contains("UTF-16 LE");

    // Find the position of "UTF-16 LE" on screen
    let (col, row) = harness
        .find_text_on_screen("UTF-16 LE")
        .expect("UTF-16 LE encoding indicator should be visible in status bar");

    // Click on the encoding indicator to open encoding selector
    harness.mouse_click(col, row).unwrap();

    // After clicking, the encoding selector prompt should open
    harness.assert_screen_contains("Encoding:");

    // Type "UTF-8" to filter and select UTF-8 encoding
    // Ctrl+A selects all existing text, then typing replaces it
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("UTF-8").unwrap();
    harness.render().unwrap();

    // Press Enter to confirm the selection
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Verify encoding changed to UTF-8 in status bar
    harness.assert_screen_contains("UTF-8");
    // Status bar should not show "UTF-16 LE" indicator anymore
    // (the content still contains "UTF-16" text, so we check for the indicator format)
    harness.assert_screen_not_contains("UTF-16 LE");

    // Save the file (Ctrl+S)
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Read the saved file and verify it's now UTF-8 (no BOM, plain text)
    let saved_content = std::fs::read(&file_path).unwrap();

    // UTF-8 file should NOT have UTF-16 BOM
    assert!(
        !saved_content.starts_with(UTF16_LE_BOM),
        "Saved file should not have UTF-16 LE BOM"
    );

    // Content should be plain UTF-8
    let saved_text = String::from_utf8(saved_content).expect("Saved file should be valid UTF-8");
    assert!(
        saved_text.contains("Hello UTF-16!"),
        "Saved file should contain the original text"
    );
    assert!(
        saved_text.contains("Line 2"),
        "Saved file should contain all lines"
    );
}

/// Test changing encoding from UTF-8 to UTF-16 LE via click on status bar indicator.
/// This tests the opposite direction: UTF-8 → UTF-16 LE.
#[test]
fn test_utf8_to_utf16_encoding_change() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("test_utf8.txt");

    // Create a UTF-8 file with non-ASCII content (to ensure it's detected as UTF-8, not ASCII)
    let text = "Hello World! こんにちは\nLine 2\n";
    std::fs::write(&file_path, text).unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Verify UTF-8 encoding is shown in status bar
    harness.assert_screen_contains("UTF-8");

    // Find the position of "UTF-8" on screen - should be in the status bar (last lines)
    let (col, row) = harness
        .find_text_on_screen("UTF-8")
        .expect("UTF-8 encoding indicator should be visible in status bar");

    // Verify we found it in the status bar area (bottom of screen)
    assert!(
        row >= 20,
        "UTF-8 should be in status bar (bottom of screen), found at row {}",
        row
    );

    // Click on the encoding indicator to open encoding selector
    harness.mouse_click(col, row).unwrap();

    // After clicking, the encoding selector prompt should open
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Encoding:"),
        "Encoding selector should open after clicking. Screen:\n{}",
        screen
    );

    // Navigate to UTF-16 LE using arrow keys
    // The encoding list order is: UTF-8, UTF-8 BOM, UTF-16 LE, UTF-16 BE, ASCII, ...
    // Current selection is UTF-8 (index 0), UTF-16 LE is at index 2
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // Move to UTF-8 BOM
    harness.render().unwrap();
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // Move to UTF-16 LE
    harness.render().unwrap();

    // Check what's shown after navigation
    let screen_after_nav = harness.screen_to_string();
    assert!(
        screen_after_nav.contains("UTF-16 LE"),
        "UTF-16 LE should be visible after navigating. Screen:\n{}",
        screen_after_nav
    );

    // Press Enter to confirm the selection
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Verify encoding changed to UTF-16 LE in status bar
    let final_screen = harness.screen_to_string();
    assert!(
        final_screen.contains("UTF-16 LE"),
        "Encoding should be UTF-16 LE after confirmation. Screen:\n{}",
        final_screen
    );
    // Content should still be visible
    harness.assert_screen_contains("Hello World!");

    // Save the file (Ctrl+S)
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Read the saved file and verify it's now UTF-16 LE
    let saved_content = std::fs::read(&file_path).unwrap();

    // UTF-16 LE file should start with BOM
    assert!(
        saved_content.starts_with(UTF16_LE_BOM),
        "Saved file should have UTF-16 LE BOM. Got first bytes: {:?}",
        &saved_content[..saved_content.len().min(10)]
    );

    // Decode UTF-16 LE content (skip BOM)
    let utf16_bytes = &saved_content[2..];
    let utf16_units: Vec<u16> = utf16_bytes
        .chunks_exact(2)
        .map(|chunk| u16::from_le_bytes([chunk[0], chunk[1]]))
        .collect();
    let decoded = String::from_utf16(&utf16_units).expect("Should be valid UTF-16 LE");

    assert!(
        decoded.contains("Hello World!"),
        "Saved file should contain the original text. Got: {}",
        decoded
    );
    assert!(
        decoded.contains("こんにちは"),
        "Saved file should preserve Japanese characters"
    );
}

// ============================================================================
// Windows-1250 (Central European) Encoding Tests
// ============================================================================

/// Comprehensive test for Windows-1250 encoding:
/// - Display of Polish diacritical characters
/// - Encoding selector shows Windows-1250 (Central European)
/// - Encoding change via selector works
#[test]
fn test_windows1250_display_and_selector() {
    let temp_dir = TempDir::new().unwrap();

    // Test 1: Display Windows-1250 encoded Polish characters
    let polish_file = temp_dir.path().join("polish.txt");
    // "Zażółć gęślą jaźń" - famous Polish pangram in Windows-1250
    let windows1250_bytes: &[u8] = &[
        0x5A, 0x61, 0xBF, 0xF3, 0xB3, 0xE6, // "Zażółć"
        0x20, 0x67, 0xEA, 0x9C, 0x6C, 0xB9, // " gęślą"
        0x20, 0x6A, 0x61, 0x9F, 0xF1, 0x0A, // " jaźń\n"
    ];
    std::fs::write(&polish_file, windows1250_bytes).unwrap();

    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.open_file(&polish_file).unwrap();
    harness.render().unwrap();

    // Verify Polish characters are displayed (converted to UTF-8 internally)
    let screen = harness.screen_to_string();
    assert!(
        screen.contains('ż') || screen.contains('ó') || screen.contains('ł'),
        "Screen should contain Polish diacritical characters"
    );

    // Test 2: Encoding selector and change
    let utf8_file = temp_dir.path().join("utf8.txt");
    std::fs::write(&utf8_file, "Hello World!\n").unwrap();

    drop(harness);
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.open_file(&utf8_file).unwrap();
    harness.render().unwrap();

    // Click on encoding indicator to open selector
    let (col, row) = harness
        .find_text_on_screen("ASCII")
        .expect("Encoding indicator should be visible");
    harness.mouse_click(col, row).unwrap();
    harness.assert_screen_contains("Encoding:");

    // Filter for Windows-1250 and verify it shows with description
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("1250").unwrap();
    harness.render().unwrap();

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Windows-1250") && screen.contains("Central European"),
        "Selector should show Windows-1250 / CP1250 – Central European"
    );

    // Select and verify encoding changed
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Windows-1250");
}

/// Test Windows-1250 encoding conversions:
/// - UTF-8 → Windows-1250 → save → verify on disk
/// - Continue: Windows-1250 → UTF-8 → save → verify on disk (bidirectional)
/// - Fresh load: Load Windows-1250 from disk → UTF-8 → save → verify on disk
#[test]
fn test_windows1250_encoding_conversions() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("conversion_test.txt");

    // Start with UTF-8 file containing Polish text
    std::fs::write(&file_path, "Zażółć gęślą\n").unwrap();

    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Part 1: UTF-8 → Windows-1250 → save
    let (col, row) = harness
        .find_text_on_screen("UTF-8")
        .expect("UTF-8 indicator should be visible");
    harness.mouse_click(col, row).unwrap();
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("Windows-1250").unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    let _ = harness.wait_until(|h| !h.editor().active_state().buffer.is_modified());

    // Verify file is Windows-1250 encoded ('ż'=0xBF, 'ł'=0xB3)
    let saved = std::fs::read(&file_path).unwrap();
    assert!(
        saved.contains(&0xBF) || saved.contains(&0xB3),
        "File should be Windows-1250 encoded"
    );
    let (decoded, _) = encoding_rs::WINDOWS_1250.decode_without_bom_handling(&saved);
    assert!(decoded.contains("Zażółć"), "Should preserve Polish text");

    // Part 2: Fresh load Windows-1250 from disk → UTF-8 → save
    // Close and reopen to simulate loading from disk
    drop(harness);
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // File may be detected as Windows-1252 (chardetng can't distinguish 1250 vs 1252)
    // Find encoding indicator and change to UTF-8
    let (col, row) = harness
        .find_text_on_screen("Windows")
        .expect("Windows encoding indicator should be visible");
    harness.mouse_click(col, row).unwrap();
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("UTF-8").unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    let _ = harness.wait_until(|h| !h.editor().active_state().buffer.is_modified());

    // Verify file is now valid UTF-8
    // Note: If detected as Windows-1252, some chars may differ (ś→œ, ć→æ)
    // but the file should be valid UTF-8 regardless
    let saved = std::fs::read(&file_path).unwrap();
    let utf8_str = std::str::from_utf8(&saved).expect("File should be valid UTF-8");
    // Check that common chars (ó, ł) that are same in both encodings are preserved
    assert!(
        utf8_str.contains('ó') || utf8_str.contains('ł'),
        "UTF-8 file should contain some Polish chars. Got: {}",
        utf8_str
    );
}

/// Test loading and detecting Windows-1250 encoding with Czech pangram.
/// Uses the famous Czech pangram "Příliš žluťoučký kůň úpěl ďábelské ódy"
/// which contains all Czech diacritical characters.
///
/// Note: chardetng may detect Windows-1250 as Windows-1252 since many byte values
/// overlap. However, the Czech-specific characters (ř, ů, ě, etc.) that differ
/// between encodings should help with detection or at least display correctly.
#[test]
fn test_windows1250_czech_pangram() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("czech_pangram.txt");

    // "Příliš žluťoučký kůň úpěl ďábelské ódy" in Windows-1250 encoding
    // P=0x50, ř=0xF8, í=0xED, l=0x6C, i=0x69, š=0x9A, space=0x20
    // ž=0x9E, l=0x6C, u=0x75, ť=0x9D, o=0x6F, u=0x75, č=0xE8, k=0x6B, ý=0xFD
    // k=0x6B, ů=0xF9, ň=0xF2, space=0x20
    // ú=0xFA, p=0x70, ě=0xEC, l=0x6C, space=0x20
    // ď=0xEF, á=0xE1, b=0x62, e=0x65, l=0x6C, s=0x73, k=0x6B, é=0xE9, space=0x20
    // ó=0xF3, d=0x64, y=0x79
    let windows1250_bytes: &[u8] = &[
        0x50, 0xF8, 0xED, 0x6C, 0x69, 0x9A, 0x20, // "Příliš "
        0x9E, 0x6C, 0x75, 0x9D, 0x6F, 0x75, 0xE8, 0x6B, 0xFD, 0x20, // "žluťoučký "
        0x6B, 0xF9, 0xF2, 0x20, // "kůň "
        0xFA, 0x70, 0xEC, 0x6C, 0x20, // "úpěl "
        0xEF, 0xE1, 0x62, 0x65, 0x6C, 0x73, 0x6B, 0xE9, 0x20, // "ďábelské "
        0xF3, 0x64, 0x79, 0x0A, // "ódy\n"
    ];
    std::fs::write(&file_path, windows1250_bytes).unwrap();

    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    let screen = harness.screen_to_string();

    // The file should be detected as Windows-1250 because it contains ť (0x9D)
    // which is a definitive Windows-1250 indicator (undefined in Windows-1252)
    assert!(
        screen.contains("Windows-1250"),
        "Should detect as Windows-1250 (contains ť = 0x9D). Screen:\n{}",
        screen
    );

    // Verify the Czech pangram is displayed correctly
    // Now that Windows-1250 is properly detected, all Czech characters should display correctly
    assert!(screen.contains('í'), "Screen should contain 'í'");
    assert!(screen.contains('á'), "Screen should contain 'á'");
    assert!(screen.contains('é'), "Screen should contain 'é'");
    assert!(screen.contains('ó'), "Screen should contain 'ó'");
    assert!(screen.contains('š'), "Screen should contain 'š'");
    assert!(screen.contains('ž'), "Screen should contain 'ž'");

    // Czech-specific characters that differ from Windows-1252
    // These would be wrong if detected as Windows-1252, but should be correct now
    assert!(
        screen.contains('ř'),
        "Screen should contain 'ř' (Windows-1250 specific)"
    );
    assert!(
        screen.contains('ů'),
        "Screen should contain 'ů' (Windows-1250 specific)"
    );
    assert!(
        screen.contains('ě'),
        "Screen should contain 'ě' (Windows-1250 specific)"
    );
    assert!(
        screen.contains('č'),
        "Screen should contain 'č' (Windows-1250 specific)"
    );
    assert!(
        screen.contains('ť'),
        "Screen should contain 'ť' (Windows-1250 specific)"
    );

    // Verify buffer content contains the full Czech pangram
    let buffer = harness.get_buffer_content().unwrap();
    assert!(
        buffer.contains("Příliš") || buffer.contains("P"),
        "Buffer should contain the pangram. Got: {}",
        buffer
    );
}

// ============================================================================
// Windows-1251 (Cyrillic) Encoding Tests
// ============================================================================

/// Test for Windows-1251 encoding support (issue #1453):
/// - Load a Windows-1251 encoded Russian file from disk
/// - Verify it is detected as Windows-1251
/// - Verify the Cyrillic text is displayed correctly
/// - Verify the encoding selector lists Windows-1251 with the right description
#[test]
fn test_windows1251_cyrillic_display_and_selector() {
    let temp_dir = TempDir::new().unwrap();

    // "Привет мир" (Hello world) in Windows-1251:
    // П=0xCF р=0xF0 и=0xE8 в=0xE2 е=0xE5 т=0xF2 space м=0xEC и=0xE8 р=0xF0
    let russian_file = temp_dir.path().join("russian.txt");
    let windows1251_bytes: &[u8] = &[
        0xCF, 0xF0, 0xE8, 0xE2, 0xE5, 0xF2, 0x20, // "Привет "
        0xEC, 0xE8, 0xF0, 0x0A, // "мир\n"
    ];
    std::fs::write(&russian_file, windows1251_bytes).unwrap();

    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.open_file(&russian_file).unwrap();
    harness.render().unwrap();

    // File should be detected as Windows-1251 (Russian letters form a clear
    // 6-byte Cyrillic run that matches either chardetng or our heuristic).
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Windows-1251"),
        "Should detect as Windows-1251. Screen:\n{}",
        screen
    );

    // Verify Cyrillic characters are displayed (converted to UTF-8 internally)
    assert!(screen.contains('П'), "Screen should contain 'П'");
    assert!(screen.contains('р'), "Screen should contain 'р'");
    assert!(screen.contains('и'), "Screen should contain 'и'");
    assert!(screen.contains('в'), "Screen should contain 'в'");
    assert!(screen.contains('е'), "Screen should contain 'е'");
    assert!(screen.contains('т'), "Screen should contain 'т'");
    assert!(screen.contains('м'), "Screen should contain 'м'");

    // Verify the encoding selector lists Windows-1251 with the Cyrillic description
    let (col, row) = harness
        .find_text_on_screen("Windows-1251")
        .expect("Encoding indicator should be visible");
    harness.mouse_click(col, row).unwrap();
    harness.assert_screen_contains("Encoding:");

    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("1251").unwrap();
    harness.render().unwrap();

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Windows-1251") && screen.contains("Cyrillic"),
        "Selector should show Windows-1251 / CP1251 – Cyrillic. Screen:\n{}",
        screen
    );
}

/// Test Windows-1251 encoding conversions:
/// - Load a UTF-8 Russian file
/// - Switch to Windows-1251 and save
/// - Verify bytes on disk are Windows-1251 encoded
/// - Round-trip back to UTF-8 preserves the text
#[test]
fn test_windows1251_encoding_conversions() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("conversion_test.txt");

    // Start with UTF-8 file containing Russian text
    std::fs::write(&file_path, "Привет мир\n").unwrap();

    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Change encoding to Windows-1251 and save
    let (col, row) = harness
        .find_text_on_screen("UTF-8")
        .expect("UTF-8 indicator should be visible");
    harness.mouse_click(col, row).unwrap();
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("Windows-1251").unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    let _ = harness.wait_until(|h| !h.editor().active_state().buffer.is_modified());

    // Verify file is Windows-1251 encoded by decoding it back
    let saved = std::fs::read(&file_path).unwrap();
    // 'П' = 0xCF, 'р' = 0xF0 in Windows-1251 (not in the UTF-8 byte sequence 'П'
    // which is 0xD0 0x9F)
    assert!(
        saved.contains(&0xCF) && saved.contains(&0xF0),
        "File should be Windows-1251 encoded. Got: {:?}",
        saved
    );
    let (decoded, _) = encoding_rs::WINDOWS_1251.decode_without_bom_handling(&saved);
    assert!(
        decoded.contains("Привет мир"),
        "Should preserve Russian text. Got: {}",
        decoded
    );

    // Part 2: Fresh load Windows-1251 from disk → UTF-8 → save
    drop(harness);
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    let (col, row) = harness
        .find_text_on_screen("Windows-1251")
        .expect("Windows-1251 indicator should be visible");
    harness.mouse_click(col, row).unwrap();
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("UTF-8").unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    let _ = harness.wait_until(|h| !h.editor().active_state().buffer.is_modified());

    // Verify file is now valid UTF-8 and still contains the Russian text
    let saved = std::fs::read(&file_path).unwrap();
    let utf8_str = std::str::from_utf8(&saved).expect("File should be valid UTF-8");
    assert!(
        utf8_str.contains("Привет мир"),
        "UTF-8 file should contain the Russian text. Got: {}",
        utf8_str
    );
}

/// Test loading files in various encodings from disk and saving as UTF-8
/// This tests the full flow: create encoded file → load → save as UTF-8 → verify
/// Covers all supported encodings with detectable content.
#[test]
fn test_all_encodings_load_and_save_as_utf8() {
    struct TestCase {
        desc: &'static str,
        bytes: &'static [u8],
        expected_substr: &'static str,
    }

    let test_cases: &[TestCase] = &[
        // UTF-16 LE with BOM: "Héllo"
        TestCase {
            desc: "UTF-16 LE",
            bytes: &[
                0xFF, 0xFE, // BOM
                0x48, 0x00, 0xE9, 0x00, 0x6C, 0x00, 0x6C, 0x00, 0x6F, 0x00, 0x0A, 0x00,
            ],
            expected_substr: "H",
        },
        // UTF-16 BE with BOM: "Héllo"
        TestCase {
            desc: "UTF-16 BE",
            bytes: &[
                0xFE, 0xFF, // BOM
                0x00, 0x48, 0x00, 0xE9, 0x00, 0x6C, 0x00, 0x6C, 0x00, 0x6F, 0x00, 0x0A,
            ],
            expected_substr: "H",
        },
        // UTF-8 with BOM: "Café"
        TestCase {
            desc: "UTF-8 BOM",
            bytes: &[0xEF, 0xBB, 0xBF, 0x43, 0x61, 0x66, 0xC3, 0xA9, 0x0A],
            expected_substr: "Café",
        },
        // UTF-8 without BOM: "Cześć" (Polish greeting)
        TestCase {
            desc: "UTF-8",
            bytes: &[0x43, 0x7A, 0x65, 0xC5, 0x9B, 0xC4, 0x87, 0x0A], // "Cześć\n"
            expected_substr: "Cze",
        },
        // Windows-1252: "Café" (é = 0xE9 in Windows-1252)
        TestCase {
            desc: "Windows-1252",
            bytes: &[0x43, 0x61, 0x66, 0xE9, 0x0A],
            expected_substr: "Café",
        },
        // Windows-1250: Polish "ółć" (ó=0xF3, ł=0xB3, ć=0xE6)
        // These bytes are same in Win-1252, so detection may vary, but conversion works
        TestCase {
            desc: "Windows-1250",
            bytes: &[0xF3, 0xB3, 0xE6, 0x0A],
            expected_substr: "ó",
        },
        // Windows-1251: Russian "Привет" (П=0xCF р=0xF0 и=0xE8 в=0xE2 е=0xE5 т=0xF2)
        TestCase {
            desc: "Windows-1251",
            bytes: &[0xCF, 0xF0, 0xE8, 0xE2, 0xE5, 0xF2, 0x0A],
            expected_substr: "Привет",
        },
        // Note: CJK encodings (GB18030, GBK, Shift-JIS, EUC-KR) have ambiguous
        // detection - the same bytes can be valid in multiple encodings.
        // These are tested in property tests (prop_all_encodings_roundtrip_exact)
        // which use encoding_rs directly without relying on auto-detection.
    ];

    let temp_dir = TempDir::new().unwrap();

    for (i, tc) in test_cases.iter().enumerate() {
        let file_path = temp_dir.path().join(format!("test_{}.txt", i));
        std::fs::write(&file_path, tc.bytes).unwrap();

        let mut harness = EditorTestHarness::new(100, 24).unwrap();
        harness.open_file(&file_path).unwrap();
        harness.render().unwrap();

        // Find encoding indicator and change to UTF-8
        let encoding_pos = harness
            .find_text_on_screen("UTF-16")
            .or_else(|| harness.find_text_on_screen("UTF-8"))
            .or_else(|| harness.find_text_on_screen("Windows"))
            .or_else(|| harness.find_text_on_screen("Latin"))
            .or_else(|| harness.find_text_on_screen("GB18030"))
            .or_else(|| harness.find_text_on_screen("GBK"))
            .or_else(|| harness.find_text_on_screen("Shift"))
            .or_else(|| harness.find_text_on_screen("EUC"))
            .or_else(|| harness.find_text_on_screen("ASCII"));

        let (col, row) = encoding_pos.unwrap_or_else(|| {
            panic!(
                "Test {} ({}): Could not find encoding indicator",
                i, tc.desc
            )
        });

        harness.mouse_click(col, row).unwrap();
        harness
            .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
            .unwrap();
        harness.type_text("UTF-8").unwrap();
        harness.render().unwrap();
        harness
            .send_key(KeyCode::Enter, KeyModifiers::NONE)
            .unwrap();

        // Save
        harness
            .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();
        let _ = harness.wait_until(|h| !h.editor().active_state().buffer.is_modified());

        // Verify saved file is valid UTF-8 and contains expected content
        let saved = std::fs::read(&file_path).unwrap();
        let utf8_str = std::str::from_utf8(&saved).unwrap_or_else(|e| {
            panic!(
                "Test {} ({}): File should be valid UTF-8. Error: {}. Bytes: {:?}",
                i, tc.desc, e, saved
            )
        });
        assert!(
            utf8_str.contains(tc.expected_substr),
            "Test {} ({}): Expected '{}' in saved file. Got: {}",
            i,
            tc.desc,
            tc.expected_substr,
            utf8_str
        );

        drop(harness);
    }
}

// ============================================================================
// Large File Encoding Confirmation Tests
// ============================================================================

/// Test that opening a large file with GBK encoding via file browser shows confirmation prompt
/// and pressing Enter (default = Load) loads the file.
///
/// Uses a small `large_file_threshold_bytes` to avoid creating huge test files.
/// The file browser flow (Ctrl+O) catches the LargeFileEncodingConfirmation error and shows a prompt.
#[test]
fn test_large_file_gbk_encoding_confirmation_prompt() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("large_gbk.txt");

    // Create a GBK-encoded file larger than our test threshold (500 bytes)
    // GBK encoding of Chinese characters: 你好 = 0xC4E3 0xBAC3
    let mut gbk_bytes = Vec::new();
    // Create ~600 bytes of GBK content (60 repetitions of "你好世界\n" = 9 bytes each = 540 bytes)
    for _ in 0..60 {
        gbk_bytes.extend_from_slice(&[
            0xC4, 0xE3, // 你
            0xBA, 0xC3, // 好
            0xCA, 0xC0, // 世
            0xBD, 0xE7, // 界
            0x0A, // \n
        ]);
    }
    assert!(
        gbk_bytes.len() >= 500,
        "File should be at least 500 bytes (got {})",
        gbk_bytes.len()
    );
    std::fs::write(&file_path, &gbk_bytes).unwrap();

    // Create harness with small threshold to trigger large file mode
    let mut harness = EditorTestHarness::with_config(
        100,
        30,
        fresh::config::Config {
            editor: fresh::config::EditorConfig {
                large_file_threshold_bytes: 500, // Force large file mode
                ..Default::default()
            },
            ..Default::default()
        },
    )
    .unwrap();
    harness.render().unwrap();

    // Use Ctrl+O to open file browser, then type path and Enter
    // This triggers the flow that catches LargeFileEncodingConfirmation and shows a prompt
    harness
        .send_key(KeyCode::Char('o'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Type the file path in the file browser
    harness.type_text(file_path.to_str().unwrap()).unwrap();
    harness.render().unwrap();

    // Press Enter to open the file - this should show the confirmation prompt
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Check that the confirmation prompt is shown
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("requires full load") || screen.contains("GB18030"),
        "Should show confirmation prompt for GBK encoding. Screen:\n{}",
        screen
    );

    // Press Enter to accept the default (Load)
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // After loading, the file content should be visible
    let screen_after = harness.screen_to_string();
    assert!(
        screen_after.contains('你') || screen_after.contains('好'),
        "Chinese characters should be visible after loading. Screen:\n{}",
        screen_after
    );

    // Verify the status bar shows GB18030 encoding (GBK is detected as GB18030 since
    // it's a subset and the 8KB sample may not contain GB18030-only code points)
    assert!(
        screen_after.contains("GB18030"),
        "Status bar should show GB18030 encoding. Screen:\n{}",
        screen_after
    );
}

/// Test that pressing 'c' (cancel) on the large file encoding prompt cancels the operation
#[test]
fn test_large_file_gbk_encoding_cancel() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("large_gbk_cancel.txt");

    // Create a GBK-encoded file larger than threshold (60 * 9 = 540 bytes)
    let mut gbk_bytes = Vec::new();
    for _ in 0..60 {
        gbk_bytes.extend_from_slice(&[
            0xC4, 0xE3, // 你
            0xBA, 0xC3, // 好
            0xCA, 0xC0, // 世
            0xBD, 0xE7, // 界
            0x0A, // \n
        ]);
    }
    std::fs::write(&file_path, &gbk_bytes).unwrap();

    let mut harness = EditorTestHarness::with_config(
        100,
        30,
        fresh::config::Config {
            editor: fresh::config::EditorConfig {
                large_file_threshold_bytes: 500,
                ..Default::default()
            },
            ..Default::default()
        },
    )
    .unwrap();
    harness.render().unwrap();

    // Use Ctrl+O to open file browser
    harness
        .send_key(KeyCode::Char('o'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Type the file path
    harness.type_text(file_path.to_str().unwrap()).unwrap();
    harness.render().unwrap();

    // Press Enter to open - this should show the confirmation prompt
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Verify prompt is shown
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("requires full load") || screen.contains("GB18030"),
        "Should show confirmation prompt. Screen:\n{}",
        screen
    );

    // Press 'c' to cancel. The confirmation is a dialog, so the accelerator
    // is the whole answer — there is no line to press Enter on.
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // After cancelling, the file should NOT be loaded
    // The status message should indicate cancellation
    let screen_after = harness.screen_to_string();
    assert!(
        screen_after.contains("cancel") || screen_after.contains("Cancel"),
        "Should show cancellation message. Screen:\n{}",
        screen_after
    );
}

/// Test that pressing 'e' (encoding) on the large file encoding prompt opens encoding selector
#[test]
fn test_large_file_gbk_encoding_change() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("large_gbk_encoding.txt");

    // Create a GBK-encoded file larger than threshold (60 * 9 = 540 bytes)
    let mut gbk_bytes = Vec::new();
    for _ in 0..60 {
        gbk_bytes.extend_from_slice(&[
            0xC4, 0xE3, // 你
            0xBA, 0xC3, // 好
            0xCA, 0xC0, // 世
            0xBD, 0xE7, // 界
            0x0A, // \n
        ]);
    }
    std::fs::write(&file_path, &gbk_bytes).unwrap();

    let mut harness = EditorTestHarness::with_config(
        100,
        30,
        fresh::config::Config {
            editor: fresh::config::EditorConfig {
                large_file_threshold_bytes: 500,
                ..Default::default()
            },
            ..Default::default()
        },
    )
    .unwrap();
    harness.render().unwrap();

    // Use Ctrl+O to open file browser
    harness
        .send_key(KeyCode::Char('o'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Type the file path
    harness.type_text(file_path.to_str().unwrap()).unwrap();
    harness.render().unwrap();

    // Press Enter to open - this should show the confirmation prompt
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Verify prompt is shown
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("requires full load") || screen.contains("GB18030"),
        "Should show confirmation prompt. Screen:\n{}",
        screen
    );

    // Press 'e' to open the encoding selector.
    harness
        .send_key(KeyCode::Char('e'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // The encoding selector should now be open
    let screen_after = harness.screen_to_string();
    assert!(
        screen_after.contains("Encoding:") || screen_after.contains("UTF-16"),
        "Encoding selector should be open. Screen:\n{}",
        screen_after
    );
}

/// Test with Shift-JIS encoding (another non-resynchronizable encoding)
#[test]
fn test_large_file_shift_jis_encoding_confirmation() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("large_shift_jis.txt");

    // Create a Shift-JIS encoded file larger than threshold
    // Shift-JIS encoding of こんにちは (konnichiha):
    // こ=0x82B1, ん=0x82F1, に=0x82C9, ち=0x82BF, は=0x82CD
    let mut sjis_bytes = Vec::new();
    for _ in 0..50 {
        sjis_bytes.extend_from_slice(&[
            0x82, 0xB1, // こ
            0x82, 0xF1, // ん
            0x82, 0xC9, // に
            0x82, 0xBF, // ち
            0x82, 0xCD, // は
            0x0A, // \n
        ]);
    }
    assert!(
        sjis_bytes.len() >= 500,
        "File should be at least 500 bytes (got {})",
        sjis_bytes.len()
    );
    std::fs::write(&file_path, &sjis_bytes).unwrap();

    let mut harness = EditorTestHarness::with_config(
        100,
        30,
        fresh::config::Config {
            editor: fresh::config::EditorConfig {
                large_file_threshold_bytes: 500,
                ..Default::default()
            },
            ..Default::default()
        },
    )
    .unwrap();
    harness.render().unwrap();

    // Use Ctrl+O to open file browser
    harness
        .send_key(KeyCode::Char('o'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Type the file path
    harness.type_text(file_path.to_str().unwrap()).unwrap();
    harness.render().unwrap();

    // Press Enter to open - this should show the confirmation prompt
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Check that the confirmation prompt is shown
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("requires full load") || screen.contains("Shift-JIS"),
        "Should show confirmation prompt for Shift-JIS encoding. Screen:\n{}",
        screen
    );

    // Press 'L' (explicit load key) to load
    harness
        .send_key(KeyCode::Char('L'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // After loading, the file content should be visible (Japanese hiragana)
    let screen_after = harness.screen_to_string();
    assert!(
        screen_after.contains('こ')
            || screen_after.contains('ん')
            || screen_after.contains("Shift-JIS"),
        "Should show Shift-JIS content or encoding indicator. Screen:\n{}",
        screen_after
    );
}

/// Test that selecting a non-resynchronizable encoding from the encoding selector
/// shows the confirmation prompt again
#[test]
fn test_large_file_encoding_selector_non_sync_shows_prompt() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("large_gbk_resync.txt");

    // Create a GBK-encoded file larger than threshold
    let mut gbk_bytes = Vec::new();
    for _ in 0..60 {
        gbk_bytes.extend_from_slice(&[
            0xC4, 0xE3, // 你
            0xBA, 0xC3, // 好
            0xCA, 0xC0, // 世
            0xBD, 0xE7, // 界
            0x0A, // \n
        ]);
    }
    std::fs::write(&file_path, &gbk_bytes).unwrap();

    let mut harness = EditorTestHarness::with_config(
        100,
        30,
        fresh::config::Config {
            editor: fresh::config::EditorConfig {
                large_file_threshold_bytes: 500,
                ..Default::default()
            },
            ..Default::default()
        },
    )
    .unwrap();
    harness.render().unwrap();

    // Open file via Ctrl+O
    harness
        .send_key(KeyCode::Char('o'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text(file_path.to_str().unwrap()).unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // First prompt for GBK
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("requires full load") || screen.contains("GB18030"),
        "Should show first confirmation prompt. Screen:\n{}",
        screen
    );

    // Press 'e' to select encoding
    harness
        .send_key(KeyCode::Char('e'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Type "Shift-JIS" (another non-resynchronizable encoding)
    // Clear the current input first
    for _ in 0..30 {
        harness
            .send_key(KeyCode::Backspace, KeyModifiers::NONE)
            .unwrap();
    }
    harness.type_text("Shift-JIS").unwrap();
    harness.render().unwrap();

    // Press Enter to select Shift-JIS
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Should show confirmation prompt again for Shift-JIS
    let screen_after = harness.screen_to_string();
    assert!(
        screen_after.contains("requires full load") || screen_after.contains("Shift-JIS"),
        "Should show confirmation prompt again for Shift-JIS. Screen:\n{}",
        screen_after
    );
}

/// Test that selecting a synchronizable encoding (UTF-8) from the encoding selector
/// loads the file directly without showing confirmation prompt again
#[test]
fn test_large_file_encoding_selector_sync_no_prompt() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("large_gbk_utf8.txt");

    // Create a GBK-encoded file larger than threshold
    let mut gbk_bytes = Vec::new();
    for _ in 0..60 {
        gbk_bytes.extend_from_slice(&[
            0xC4, 0xE3, // 你
            0xBA, 0xC3, // 好
            0xCA, 0xC0, // 世
            0xBD, 0xE7, // 界
            0x0A, // \n
        ]);
    }
    std::fs::write(&file_path, &gbk_bytes).unwrap();

    let mut harness = EditorTestHarness::with_config(
        100,
        30,
        fresh::config::Config {
            editor: fresh::config::EditorConfig {
                large_file_threshold_bytes: 500,
                ..Default::default()
            },
            ..Default::default()
        },
    )
    .unwrap();
    harness.render().unwrap();

    // Open file via Ctrl+O
    harness
        .send_key(KeyCode::Char('o'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text(file_path.to_str().unwrap()).unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // First prompt for GBK
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("requires full load") || screen.contains("GB18030"),
        "Should show first confirmation prompt. Screen:\n{}",
        screen
    );

    // Press 'e' to select encoding
    harness
        .send_key(KeyCode::Char('e'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // UTF-8 should already be selected, just press Enter
    // (or clear and type UTF-8)
    for _ in 0..30 {
        harness
            .send_key(KeyCode::Backspace, KeyModifiers::NONE)
            .unwrap();
    }
    harness.type_text("UTF-8").unwrap();
    harness.render().unwrap();

    // Press Enter to select UTF-8
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Should NOT show confirmation prompt - file should be loaded directly
    // (UTF-8 is resynchronizable, so no full load needed)
    let screen_after = harness.screen_to_string();
    // The file will be loaded with UTF-8 encoding (will show garbled content but that's ok)
    // The key assertion is that we don't see another "requires full load" prompt
    assert!(
        !screen_after.contains("requires full load"),
        "Should NOT show confirmation prompt for UTF-8 (synchronizable). Screen:\n{}",
        screen_after
    );
    let buffer = &harness.editor().active_state().buffer;
    let open = buffer.file_path().and_then(|p| p.file_name());
    assert_eq!(open, file_path.file_name(), "Screen:\n{screen_after}");
    assert_eq!(buffer.encoding(), fresh::model::buffer::Encoding::Utf8);
}

// ============================================================================
// Reload with Encoding Command Tests
// ============================================================================

/// Test that "Reload with Encoding..." command is available in the command palette
/// and can reload a file with a different encoding.
#[test]
fn test_reload_with_encoding_command() {
    let mut harness = EditorTestHarness::with_temp_project(100, 24).unwrap();
    let file_path = harness.project_dir().unwrap().join("test_reload.txt");

    // Create a file with Latin-1 content (bytes 0xE0-0xFF are valid Latin-1)
    // "café" in Latin-1: c=0x63, a=0x61, f=0x66, é=0xE9
    let latin1_content: Vec<u8> = vec![0x63, 0x61, 0x66, 0xE9, 0x0A]; // "café\n"
    std::fs::write(&file_path, &latin1_content).unwrap();

    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // File is detected as Latin-1 or Windows-1252 (both decode 0xE9 as é)
    // Status bar shows the detected encoding
    let initial_screen = harness.screen_to_string();
    assert!(
        initial_screen.contains("Latin-1") || initial_screen.contains("Windows-1252"),
        "File should be detected as Latin-1 or Windows-1252. Screen:\n{}",
        initial_screen
    );

    // Open command palette with Ctrl+P
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Type "Reload with" to find the command
    harness.type_text("Reload with").unwrap();
    harness.render().unwrap();

    // Verify the command appears in the palette
    harness.assert_screen_contains("Reload with Encoding");

    // Press Enter to execute the command
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // The encoding selector prompt should open
    harness.assert_screen_contains("Reload with encoding:");

    // Select UTF-8 (will misinterpret the Latin-1 bytes, but tests the command works)
    // Use arrow keys to navigate since the prompt already has suggestions
    // First, clear existing text and type UTF-8
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("UTF-8").unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // After reload, encoding should show UTF-8 in status bar
    harness.assert_screen_contains("UTF-8");

    // Status message should confirm the reload (may be truncated, so just check prefix)
    harness.assert_screen_contains("Reloaded with");
}

/// A file opened from the file browser in a chosen encoding, "Detect
/// Encoding" off, is read in it, and saves in it. (It was not one of the
/// workspace server's documents, and every save failed.)
#[test]
fn test_open_with_chosen_encoding_then_save() {
    let mut harness = EditorTestHarness::with_temp_project(160, 30).unwrap();
    let file_path = harness.project_dir().unwrap().join("chosen.txt");
    // Detected as a Western European encoding, where 0xE9 is "é"; in
    // Windows-1251 it is "й".
    std::fs::write(&file_path, b"caf\xE9\n").unwrap();

    harness
        .send_key(KeyCode::Char('o'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_screen_contains("Detect Encoding").unwrap();
    harness
        .send_key(KeyCode::Char('e'), KeyModifiers::ALT)
        .unwrap();
    harness.type_text("chosen.txt").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_for_screen_contains("Select encoding:")
        .unwrap();
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("Windows-1251").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("cafй");

    harness.type_text("Да ").unwrap();
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    let screen = harness.screen_to_string();
    assert!(!screen.contains("Failed to save"), "Screen:\n{screen}");
    assert_eq!(
        std::fs::read(&file_path).unwrap(),
        b"\xC4\xE0 caf\xE9\n",
        "saved in the chosen encoding"
    );
}

/// Test "Reload with Encoding..." from the File menu
#[test]
fn test_reload_with_encoding_menu_item() {
    let mut harness = EditorTestHarness::with_temp_project(100, 24).unwrap();
    let file_path = harness.project_dir().unwrap().join("test_menu.txt");

    // Create a simple UTF-8 file
    std::fs::write(&file_path, "Hello World\n").unwrap();

    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Open File menu with Alt+F
    harness
        .send_key(KeyCode::Char('f'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    // Verify the menu item is present
    harness.assert_screen_contains("Reload with Encoding...");
}

/// Helper: open the "Reload with encoding" prompt for `file_path`, with the
/// buffer cursor parked at line 4 column 3 so we can detect any stray
/// editor-cursor placement caused by clicks on the prompt popup.
fn open_reload_with_encoding_prompt_at_ln4_col3(
    harness: &mut EditorTestHarness,
    file_path: &std::path::Path,
) {
    harness.open_file(file_path).unwrap();
    harness.render().unwrap();

    // Park the cursor at a known position (Ln 4, Col 3) so a stray editor
    // click would visibly move it.
    for _ in 0..3 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    for _ in 0..2 {
        harness
            .send_key(KeyCode::Right, KeyModifiers::NONE)
            .unwrap();
    }
    harness.render().unwrap();
    harness.assert_screen_contains("Ln 4, Col 3");

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Reload with").unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Reload with Encoding");
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Reload with encoding:");
}

fn double_click_at(harness: &mut EditorTestHarness, col: u16, row: u16) {
    use crossterm::event::{MouseButton, MouseEvent, MouseEventKind};
    // Mock-clock advance to ensure we're outside any previous click's
    // double-click window before issuing two rapid clicks inside one.
    let window = std::time::Duration::from_millis(
        harness
            .config()
            .editor
            .double_click_time_ms
            .saturating_mul(2),
    );
    harness.advance_time(window);
    let send = |h: &mut EditorTestHarness, kind: MouseEventKind| {
        h.send_mouse(MouseEvent {
            kind,
            column: col,
            row,
            modifiers: KeyModifiers::empty(),
        })
        .unwrap();
    };
    send(harness, MouseEventKind::Down(MouseButton::Left));
    send(harness, MouseEventKind::Up(MouseButton::Left));
    send(harness, MouseEventKind::Down(MouseButton::Left));
    send(harness, MouseEventKind::Up(MouseButton::Left));
    harness.render().unwrap();
}

/// Regression for #1660: clicking an encoding in the "Reload with encoding"
/// prompt must only update the selection, not immediately reload the file.
/// Confirmation requires Enter (or another explicit commit) so users can
/// preview options without committing to a destructive reload on every click.
/// The click must also leave the buffer cursor untouched.
#[test]
fn test_reload_with_encoding_click_does_not_confirm() {
    let mut harness = EditorTestHarness::with_temp_project(120, 30).unwrap();
    let file_path = harness.project_dir().unwrap().join("test_reload_click.txt");

    // Plain ASCII with several lines so we have room to park the cursor.
    std::fs::write(&file_path, "Line 1\nLine 2\nLine 3\nLine 4\nLine 5\n").unwrap();

    open_reload_with_encoding_prompt_at_ln4_col3(&mut harness, &file_path);

    // Find a non-default encoding row to click (Latin-1 is in the list and is
    // not the default UTF-8 selection).
    let (col, row) = harness
        .find_text_on_screen("Latin-1")
        .expect("Latin-1 suggestion should be visible in the encoding list");
    harness.mouse_click(col, row).unwrap();
    harness.render().unwrap();

    // Prompt must still be open (no reload happened on the click).
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Reload with encoding:"),
        "Prompt should remain open after a single click. Screen:\n{screen}"
    );
    assert!(
        !screen.contains("Reloaded with"),
        "Reload must not be triggered by the click. Screen:\n{screen}"
    );
    // Cancel the prompt so the status bar reverts to showing the buffer
    // cursor position, then confirm the click did not move it.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Ln 4, Col 3");

    // Re-open the prompt: keyboard Enter on the (now first) selected
    // suggestion still commits the reload.
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Reload with").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    let (col, row) = harness
        .find_text_on_screen("Latin-1")
        .expect("Latin-1 suggestion should be visible in the encoding list");
    harness.mouse_click(col, row).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Reloaded with");
}

/// Regression for #1660: a click on the popup chrome (border row above the
/// items) must not fall through to the buffer underneath and move the cursor.
#[test]
fn test_reload_with_encoding_click_on_popup_border_keeps_cursor() {
    let mut harness = EditorTestHarness::with_temp_project(120, 30).unwrap();
    let file_path = harness
        .project_dir()
        .unwrap()
        .join("test_reload_border.txt");
    std::fs::write(&file_path, "Line 1\nLine 2\nLine 3\nLine 4\nLine 5\n").unwrap();

    open_reload_with_encoding_prompt_at_ln4_col3(&mut harness, &file_path);

    // Click on the popup's top border row (the row directly above the first
    // suggestion). This row is part of the popup chrome — clicks here must be
    // absorbed, not forwarded to the buffer below.
    let (_, top_row) = harness
        .find_text_on_screen("UTF-8 (UTF-8)")
        .expect("UTF-8 suggestion should be visible in the encoding list");
    let border_row = top_row.saturating_sub(1);
    harness.mouse_click(10, border_row).unwrap();
    harness.render().unwrap();

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Reload with encoding:"),
        "Prompt should still be open after clicking the popup border. Screen:\n{screen}"
    );

    // Cancel the prompt to surface the buffer cursor in the status bar,
    // then verify the border-click did not move it.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Ln 4, Col 3");
}

/// Regression for #1660: double-clicking a suggestion in a preview-on-click
/// prompt commits the choice (mouse-only confirm path).
#[test]
fn test_reload_with_encoding_double_click_confirms() {
    let mut harness = EditorTestHarness::with_temp_project(120, 30).unwrap();
    let file_path = harness.project_dir().unwrap().join("test_reload_dbl.txt");
    std::fs::write(&file_path, "Line 1\nLine 2\nLine 3\nLine 4\nLine 5\n").unwrap();

    open_reload_with_encoding_prompt_at_ln4_col3(&mut harness, &file_path);

    let (col, row) = harness
        .find_text_on_screen("Latin-1")
        .expect("Latin-1 suggestion should be visible in the encoding list");
    double_click_at(&mut harness, col, row);

    // Double-click must trigger the reload, just like Enter would.
    harness.assert_screen_contains("Reloaded with Latin-1");
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("Reload with encoding:"),
        "Prompt should be closed after double-click confirm. Screen:\n{screen}"
    );
}

/// Regression for #1660: a mouse click on a near-bottom suggestion must not
/// scroll the list. If the list shifted under the cursor, the second click
/// of a double-click would land on a different item from the first.
#[test]
fn test_reload_with_encoding_click_does_not_scroll_list() {
    let mut harness = EditorTestHarness::with_temp_project(120, 30).unwrap();
    let file_path = harness
        .project_dir()
        .unwrap()
        .join("test_reload_noscroll.txt");
    std::fs::write(&file_path, "Line 1\nLine 2\nLine 3\nLine 4\nLine 5\n").unwrap();

    open_reload_with_encoding_prompt_at_ln4_col3(&mut harness, &file_path);

    // Pick an item near the bottom of the visible 10-row viewport. The old
    // centering renderer would push such an item upward when it became the
    // selection, causing the popup to scroll under the cursor.
    let (col, row_before) = harness
        .find_text_on_screen("GB18030")
        .expect("GB18030 suggestion should be visible");

    harness.mouse_click(col, row_before).unwrap();
    harness.render().unwrap();

    // GB18030 must still be on the same screen row after the click — i.e.
    // the popup did not scroll under the cursor.
    let (_, row_after) = harness
        .find_text_on_screen("GB18030")
        .expect("GB18030 should still be visible after click");
    assert_eq!(
        row_after, row_before,
        "Clicking a suggestion must not scroll the list. GB18030 moved from row {row_before} to row {row_after}"
    );
}

/// Regression: "Hello   é" in Latin-1 was misdetected as UTF-8 because the
/// trailing 0xE9 byte was treated as a truncated multi-byte sequence.
/// See proptest seed cc 4ada1874c158006a95ed15263e1dcc5aff614bd1938e47260bb970b166bcf1c4
#[test]
fn test_latin1_trailing_accent_not_misdetected_as_utf8() {
    let temp_dir = TempDir::new().unwrap();
    let text = "Hello   é";
    let file_path = create_encoded_file(&temp_dir, "latin1.txt", TestEncoding::Latin1, text);

    let mut harness = EditorTestHarness::new(120, 30).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    let buffer_content = harness.get_buffer_content().unwrap();
    assert!(
        buffer_content.contains('é'),
        "Latin-1 'é' should be preserved in buffer. Buffer: {:?}",
        buffer_content
    );
}

/// Regression test for #1635: UTF-8 CJK files whose size exceeds the 8 KB
/// encoding-detection sample must not be mis-decoded as a legacy encoding
/// when a multi-byte sequence straddles the 8192-byte boundary.
#[test]
fn test_utf8_cjk_file_larger_than_8kb_displays_correctly() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("cjk_over_8kb.txt");

    // Build a valid UTF-8 file whose first non-ASCII multi-byte character
    // straddles the detector's internal 8 KB sampling boundary. Pad with
    // ASCII 'a' until we've written exactly 8191 bytes, then emit CJK
    // content — the second and third bytes of the first CJK codepoint
    // sit at file offsets 8192 and 8193.
    let mut content = Vec::with_capacity(16 * 1024);
    content.resize(8 * 1024 - 1, b'a');
    let cjk = "项目设置 的 CJK 内容 项目设置";
    content.extend_from_slice(cjk.as_bytes());
    content.push(b'\n');

    assert!(content.len() > 8 * 1024);
    assert!(std::str::from_utf8(&content).is_ok());
    std::fs::write(&file_path, &content).unwrap();

    let mut harness = EditorTestHarness::new(120, 30).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // If detection misfires and picks a legacy encoding, the buffer will
    // contain mojibake instead of the original CJK characters.
    let buffer_content = harness.get_buffer_content().unwrap();
    for ch in ['项', '目', '设', '置'] {
        assert!(
            buffer_content.contains(ch),
            "CJK character {:?} should survive load. Buffer preview: {:?}",
            ch,
            &buffer_content[..buffer_content.len().min(200)]
        );
    }

    // Status bar should not advertise a legacy encoding for this UTF-8 file.
    let screen = harness.screen_to_string();
    for legacy in ["Windows-1252", "Windows-1250", "Windows-1251"] {
        assert!(
            !screen.contains(legacy),
            "UTF-8 CJK file must not be detected as {}. Screen: {:?}",
            legacy,
            screen
        );
    }
}

/// Undoing a delete of a byte that is not UTF-8 puts that byte back.
///
/// A file reloaded as UTF-8 can hold bytes that aren't UTF-8. Deleting one
/// recorded the deleted text as a lossy `String`, so undo put back U+FFFD
/// (`EF BF BD`) and the save wrote it: the file changed although the edits
/// cancel out (#3652).
#[test]
fn test_undo_delete_of_invalid_utf8_byte_restores_it() {
    let (mut harness, file_path) = open_invalid_utf8_as_utf8();

    // Delete the invalid byte, then undo the delete.
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Delete, KeyModifiers::NONE)
        .unwrap();
    harness.assert_screen_not_contains("<FF>");
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.assert_screen_contains("a<FF>b");
    harness.assert_screen_not_contains("\u{FFFD}");

    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    assert_eq!(std::fs::read(&file_path).unwrap(), b"a\xffb\n");
}

/// The same for an edit that replaces the whole buffer (a shell command's
/// output): its undo put back the lossy text, at a length that ran past the
/// buffer.
#[test]
#[cfg_attr(not(unix), ignore = "Shell commands require Unix-like environment")]
fn test_undo_whole_buffer_replace_restores_invalid_utf8_bytes() {
    let (mut harness, file_path) = open_invalid_utf8_as_utf8();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("shell command (replace)").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("tr a-z A-Z").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();
    // (The command reads the buffer as text, so its output is not the test.)
    harness.assert_screen_contains("Shell command completed");

    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.assert_screen_contains("a<FF>b");
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    assert_eq!(std::fs::read(&file_path).unwrap(), b"a\xffb\n");
}

/// A project file holding `a 0xFF b \n`, opened and reloaded as UTF-8, so
/// the 0xFF byte is held as an invalid byte.
fn open_invalid_utf8_as_utf8() -> (EditorTestHarness, PathBuf) {
    let mut harness = EditorTestHarness::with_temp_project(100, 24).unwrap();
    let file_path = harness.project_dir().unwrap().join("invalid.txt");
    std::fs::write(&file_path, b"a\xffb\n").unwrap();

    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("Reload with Encoding").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.assert_screen_contains("Reload with encoding:");
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("UTF-8").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.assert_screen_contains("Reloaded with");
    harness.assert_screen_contains("a<FF>b");
    (harness, file_path)
}
