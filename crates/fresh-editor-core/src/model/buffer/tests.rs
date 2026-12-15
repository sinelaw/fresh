use crate::model::filesystem::StdFileSystem;
use std::sync::Arc;

fn test_fs() -> Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> {
    Arc::new(StdFileSystem)
}
use super::*;
use crate::model::host_path::{AsHostPath, HostPath, HostPathBuf};

/// A search for `regex` reaching back `overlap` bytes at window edges.
fn q(regex: &regex::bytes::Regex, overlap: usize) -> SearchQuery {
    SearchQuery {
        regex: regex.clone(),
        overlap,
    }
}

/// Open a file via the normal load path (small empty file) then
/// grow it through `extend_streaming` — the path the
/// openFileStreaming + refreshBufferFromDisk plugin APIs use.
/// Verifies that line indexing survives the growth so callers like
/// the scrollbar's visual-row index see a real `line_count()`.
#[test]
fn test_streaming_load_and_extend() {
    let tmp = tempfile::NamedTempFile::new().unwrap();
    std::fs::write(tmp.path(), b"").unwrap();

    // Open the empty file via the normal threshold-based loader.
    // Below the threshold this takes the small-file path, which produces a
    // Loaded buffer with `line_feed_cnt = Some(0)`.
    let mut buf = TextBuffer::load_from_file(
        tmp.path(),
        crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
        test_fs(),
    )
    .unwrap();
    assert_eq!(buf.total_bytes(), 0);
    assert_eq!(buf.line_count(), Some(1)); // empty doc = 1 line

    // Simulate the producer writing some bytes (no newline yet).
    std::fs::write(tmp.path(), b"hello").unwrap();
    buf.extend_streaming(tmp.path(), 5);
    assert_eq!(buf.total_bytes(), 5);
    // 1 (existing empty line) + 0 new newlines = 1 logical line
    assert_eq!(buf.line_count(), Some(1));

    // Add more bytes — including a newline.
    std::fs::write(tmp.path(), b"hello\nworld\n").unwrap();
    buf.extend_streaming(tmp.path(), 12);
    assert_eq!(buf.total_bytes(), 12);
    // The appended region "\nworld\n" contains 2 newlines → 3 lines total.
    assert_eq!(buf.line_count(), Some(3));

    // Reading the full range should see the latest on-disk bytes via
    // lazy chunk loading.
    let text = buf.get_text_range_mut(0, 12).unwrap();
    assert_eq!(text, b"hello\nworld\n");
}

#[test]
fn test_empty_buffer() {
    let buffer = TextBuffer::empty(test_fs());
    assert_eq!(buffer.total_bytes(), 0);
    assert_eq!(buffer.line_count(), Some(1)); // Empty doc has 1 line
}

#[test]
fn test_line_positions_multiline() {
    let buffer = TextBuffer::from_bytes(b"Hello\nNew Line\nWorld!".to_vec(), test_fs());

    // Check line count
    assert_eq!(buffer.line_count(), Some(3));

    // Check line starts
    assert_eq!(buffer.line_start_offset(0), Some(0)); // "Hello\n" starts at 0
    assert_eq!(buffer.line_start_offset(1), Some(6)); // "New Line\n" starts at 6
    assert_eq!(buffer.line_start_offset(2), Some(15)); // "World!" starts at 15

    // Check offset_to_position
    assert_eq!(buffer.offset_to_position(0).unwrap().line, 0); // Start of "Hello"
    assert_eq!(buffer.offset_to_position(5).unwrap().line, 0); // End of "Hello" (before \n)
    assert_eq!(buffer.offset_to_position(6).unwrap().line, 1); // Start of "New Line"
    assert_eq!(buffer.offset_to_position(14).unwrap().line, 1); // End of "New Line" (before \n)
    assert_eq!(buffer.offset_to_position(15).unwrap().line, 2); // Start of "World!"

    // Check line_col_to_position
    assert_eq!(buffer.line_col_to_position(0, 5), 5); // End of line 0
    assert_eq!(buffer.line_col_to_position(1, 0), 6); // Start of line 1
    assert_eq!(buffer.line_col_to_position(1, 8), 14); // End of line 1
    assert_eq!(buffer.line_col_to_position(2, 0), 15); // Start of line 2
}

#[test]
fn test_new_from_content() {
    let buffer = TextBuffer::from_bytes(b"hello\nworld".to_vec(), test_fs());
    assert_eq!(buffer.total_bytes(), 11);
    assert_eq!(buffer.line_count(), Some(2));
}

#[test]
fn test_get_all_text() {
    let buffer = TextBuffer::from_bytes(b"hello\nworld".to_vec(), test_fs());
    assert_eq!(buffer.get_all_text().unwrap(), b"hello\nworld");
}

#[test]
fn test_insert_at_start() {
    let mut buffer = TextBuffer::from_bytes(b"world".to_vec(), test_fs());
    buffer.insert_bytes(0, b"hello ".to_vec());

    assert_eq!(buffer.get_all_text().unwrap(), b"hello world");
    assert_eq!(buffer.total_bytes(), 11);
}

#[test]
fn test_insert_in_middle() {
    let mut buffer = TextBuffer::from_bytes(b"helloworld".to_vec(), test_fs());
    buffer.insert_bytes(5, b" ".to_vec());

    assert_eq!(buffer.get_all_text().unwrap(), b"hello world");
    assert_eq!(buffer.total_bytes(), 11);
}

#[test]
fn test_insert_at_end() {
    let mut buffer = TextBuffer::from_bytes(b"hello".to_vec(), test_fs());
    buffer.insert_bytes(5, b" world".to_vec());

    assert_eq!(buffer.get_all_text().unwrap(), b"hello world");
    assert_eq!(buffer.total_bytes(), 11);
}

#[test]
fn test_insert_with_newlines() {
    let mut buffer = TextBuffer::from_bytes(b"hello".to_vec(), test_fs());
    buffer.insert_bytes(5, b"\nworld\ntest".to_vec());

    assert_eq!(buffer.get_all_text().unwrap(), b"hello\nworld\ntest");
    assert_eq!(buffer.line_count(), Some(3));
}

#[test]
fn test_delete_from_start() {
    let mut buffer = TextBuffer::from_bytes(b"hello world".to_vec(), test_fs());
    buffer.delete_bytes(0, 6);

    assert_eq!(buffer.get_all_text().unwrap(), b"world");
    assert_eq!(buffer.total_bytes(), 5);
}

#[test]
fn test_delete_from_middle() {
    let mut buffer = TextBuffer::from_bytes(b"hello world".to_vec(), test_fs());
    buffer.delete_bytes(5, 1);

    assert_eq!(buffer.get_all_text().unwrap(), b"helloworld");
    assert_eq!(buffer.total_bytes(), 10);
}

#[test]
fn test_delete_from_end() {
    let mut buffer = TextBuffer::from_bytes(b"hello world".to_vec(), test_fs());
    buffer.delete_bytes(6, 5);

    assert_eq!(buffer.get_all_text().unwrap(), b"hello ");
    assert_eq!(buffer.total_bytes(), 6);
}

#[test]
fn test_delete_with_newlines() {
    let mut buffer = TextBuffer::from_bytes(b"hello\nworld\ntest".to_vec(), test_fs());
    buffer.delete_bytes(5, 7); // Delete "\nworld\n"

    assert_eq!(buffer.get_all_text().unwrap(), b"hellotest");
    assert_eq!(buffer.line_count(), Some(1));
}

#[test]
fn test_offset_position_conversions() {
    let buffer = TextBuffer::from_bytes(b"hello\nworld\ntest".to_vec(), test_fs());

    let pos = buffer.offset_to_position(0);
    assert_eq!(pos, Some(Position { line: 0, column: 0 }));

    let pos = buffer.offset_to_position(6);
    assert_eq!(pos, Some(Position { line: 1, column: 0 }));

    let offset = buffer.position_to_offset(Position { line: 1, column: 0 });
    assert_eq!(offset, 6);
}

#[test]
fn test_insert_at_position() {
    let mut buffer = TextBuffer::from_bytes(b"hello\nworld".to_vec(), test_fs());
    buffer.insert_at_position(Position { line: 1, column: 0 }, b"beautiful ".to_vec());

    assert_eq!(buffer.get_all_text().unwrap(), b"hello\nbeautiful world");
}

#[test]
fn test_delete_range() {
    let mut buffer = TextBuffer::from_bytes(b"hello\nworld\ntest".to_vec(), test_fs());

    let start = Position { line: 0, column: 5 };
    let end = Position { line: 2, column: 0 };
    buffer.delete_range(start, end);

    assert_eq!(buffer.get_all_text().unwrap(), b"hellotest");
}

#[test]
fn test_get_line() {
    let buffer = TextBuffer::from_bytes(b"hello\nworld\ntest".to_vec(), test_fs());

    assert_eq!(buffer.get_line(0), Some(b"hello\n".to_vec()));
    assert_eq!(buffer.get_line(1), Some(b"world\n".to_vec()));
    assert_eq!(buffer.get_line(2), Some(b"test".to_vec()));
    assert_eq!(buffer.get_line(3), None);
}

#[test]
fn test_multiple_operations() {
    let mut buffer = TextBuffer::from_bytes(b"line1\nline2\nline3".to_vec(), test_fs());

    buffer.insert_bytes(0, b"start\n".to_vec());
    assert_eq!(buffer.line_count(), Some(4));

    buffer.delete_bytes(6, 6); // Delete "line1\n"
    assert_eq!(buffer.line_count(), Some(3));

    buffer.insert_bytes(6, b"new\n".to_vec());
    assert_eq!(buffer.line_count(), Some(4));

    let text = buffer.get_all_text().unwrap();
    assert_eq!(text, b"start\nnew\nline2\nline3");
}

#[test]
fn test_get_text_range() {
    let buffer = TextBuffer::from_bytes(b"hello world".to_vec(), test_fs());

    assert_eq!(buffer.get_text_range(0, 5), Some(b"hello".to_vec()));
    assert_eq!(buffer.get_text_range(6, 5), Some(b"world".to_vec()));
    assert_eq!(buffer.get_text_range(0, 11), Some(b"hello world".to_vec()));
}

#[test]
fn test_empty_operations() {
    let mut buffer = TextBuffer::from_bytes(b"hello".to_vec(), test_fs());

    buffer.insert_bytes(2, Vec::new());
    assert_eq!(buffer.get_all_text().unwrap(), b"hello");

    buffer.delete_bytes(2, 0);
    assert_eq!(buffer.get_all_text().unwrap(), b"hello");
}

#[test]
fn test_sequential_inserts_at_beginning() {
    // Regression test for piece tree duplicate insertion bug
    let mut buffer = TextBuffer::from_bytes(b"initial\ntext".to_vec(), test_fs());

    // Delete all
    buffer.delete_bytes(0, 12);
    assert_eq!(buffer.get_all_text().unwrap(), b"");

    // Insert 'a' at 0
    buffer.insert_bytes(0, vec![b'a']);
    assert_eq!(buffer.get_all_text().unwrap(), b"a");

    // Insert 'b' at 0 (should give "ba")
    buffer.insert_bytes(0, vec![b'b']);
    assert_eq!(buffer.get_all_text().unwrap(), b"ba");
}

// ===== Phase 1-3: Large File Support Tests =====

mod large_file_support {
    use super::*;
    use crate::model::piece_tree::StringBuffer;
    use std::fs::File;
    use std::io::Write;
    use tempfile::TempDir;

    // Phase 1: Option<usize> Type Safety Tests

    #[test]
    fn test_line_feed_count_is_some_for_loaded_buffer() {
        let buffer = StringBuffer::new(0, b"hello\nworld\ntest".to_vec());
        assert_eq!(buffer.line_feed_count(), Some(2));
    }

    #[test]
    fn test_line_feed_count_is_none_for_unloaded_buffer() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("test.txt");

        let buffer = StringBuffer::new_unloaded(0, file_path, 0, 100);
        assert_eq!(buffer.line_feed_count(), None);
    }

    #[test]
    fn test_line_count_is_some_for_small_buffer() {
        let buffer = TextBuffer::from_bytes(b"hello\nworld\ntest".to_vec(), test_fs());
        assert_eq!(buffer.line_count(), Some(3));
    }

    #[test]
    fn test_piece_tree_works_with_none_line_count() {
        // Create a buffer with no line count information
        let buffer = StringBuffer::new_loaded(0, b"hello\nworld".to_vec(), false);
        assert_eq!(buffer.line_feed_count(), None);

        // Create piece tree without line feed count
        use crate::model::piece_tree::{BufferLocation, PieceTree};
        let tree = PieceTree::new(BufferLocation::Stored(0), 0, 11, None);

        // line_count should return None
        assert_eq!(tree.line_count(), None);
    }

    // Phase 2: BufferData Enum Tests

    #[test]
    fn test_buffer_data_loaded_variant() {
        let data = b"hello world".to_vec();
        let buffer = StringBuffer::new_loaded(0, data.clone(), true);

        assert!(buffer.is_loaded());
        assert_eq!(buffer.get_data(), Some(&data[..]));
        assert!(buffer.get_line_starts().is_some());
    }

    #[test]
    fn test_buffer_data_loaded_without_line_starts() {
        let data = b"hello\nworld".to_vec();
        let buffer = StringBuffer::new_loaded(0, data.clone(), false);

        assert!(buffer.is_loaded());
        assert_eq!(buffer.get_data(), Some(&data[..]));
        assert_eq!(buffer.get_line_starts(), None); // No line indexing
    }

    #[test]
    fn test_buffer_data_unloaded_variant() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("test.txt");

        let buffer = StringBuffer::new_unloaded(0, file_path.clone(), 0, 100);

        assert!(!buffer.is_loaded());
        assert_eq!(buffer.get_data(), None);
        assert_eq!(buffer.get_line_starts(), None);
    }

    #[test]
    fn test_buffer_load_method() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("test.txt");

        // Create test file
        let test_data = b"hello world";
        File::create(&file_path)
            .unwrap()
            .write_all(test_data)
            .unwrap();

        // Create unloaded buffer
        let mut buffer = StringBuffer::new_unloaded(0, file_path, 0, test_data.len());
        assert!(!buffer.is_loaded());

        // Load the buffer using local filesystem
        let fs = crate::model::filesystem::StdFileSystem;
        buffer.load(&fs).unwrap();

        // Now it should be loaded
        assert!(buffer.is_loaded());
        assert_eq!(buffer.get_data(), Some(&test_data[..]));
    }

    #[test]
    fn test_string_buffer_new_vs_new_loaded() {
        let data = b"hello\nworld".to_vec();

        // StringBuffer::new should compute line starts
        let buf1 = StringBuffer::new(0, data.clone());
        assert!(buf1.is_loaded());
        assert!(buf1.get_line_starts().is_some());
        assert_eq!(buf1.line_feed_count(), Some(1));

        // StringBuffer::new_loaded with compute_lines=false should not
        let buf2 = StringBuffer::new_loaded(0, data.clone(), false);
        assert!(buf2.is_loaded());
        assert_eq!(buf2.get_line_starts(), None);
        assert_eq!(buf2.line_feed_count(), None);
    }

    // Phase 3: Large File Detection Tests

    #[test]
    fn test_load_small_file_eager_loading() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("small.txt");

        // Create a small file (10 bytes, well under the threshold)
        let test_data = b"hello\ntest";
        File::create(&file_path)
            .unwrap()
            .write_all(test_data)
            .unwrap();

        // Load with the default threshold
        let buffer = TextBuffer::load_from_file(
            &file_path,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        )
        .unwrap();

        // Should be eagerly loaded (not large_file mode)
        assert!(!buffer.file_kind.is_large_file());
        assert_eq!(buffer.total_bytes(), test_data.len());
        assert_eq!(buffer.line_count(), Some(2)); // Has line indexing
        assert_eq!(buffer.get_all_text().unwrap(), test_data);

        // The buffer should be loaded
        assert!(buffer.buffers[0].is_loaded());
    }

    /// Content with binary control bytes (a NUL) is normally flagged as
    /// binary — this guards the precondition for the force-text test below.
    #[test]
    fn test_load_binary_content_detected_as_binary() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("scrollback.txt");

        // ANSI-colored text with embedded control bytes (NUL + DEL) such as
        // raw PTY output can produce.
        let data = b"\x1b[31mhello\x00world\x7f\x1b[0m\n";
        File::create(&file_path).unwrap().write_all(data).unwrap();

        let buffer = TextBuffer::load_from_file(
            &file_path,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        )
        .unwrap();
        assert!(
            buffer.is_binary(),
            "control bytes should trip binary detection on the normal load path"
        );
    }

    /// `load_from_file_force_text` must keep the buffer in text mode even when
    /// the bytes would otherwise be flagged as binary — the terminal
    /// scrollback path relies on this so ANSI colors render (#2449).
    #[test]
    fn test_load_force_text_skips_binary_detection() {
        let temp_dir = TempDir::new().unwrap();

        // Same binary-tripping content, small-file path.
        let small = temp_dir.path().join("small.txt");
        let data = b"\x1b[31mhello\x00world\x7f\x1b[0m\n";
        File::create(&small).unwrap().write_all(data).unwrap();
        let buffer = TextBuffer::load_from_file_force_text(
            &small,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        )
        .unwrap();
        assert!(
            !buffer.is_binary(),
            "force_text small-file load must not flag the buffer binary"
        );

        // Large-file (lazy) path: force the large branch with a tiny threshold.
        let large = temp_dir.path().join("large.txt");
        File::create(&large).unwrap().write_all(data).unwrap();
        let buffer = TextBuffer::load_from_file_force_text(&large, 1, test_fs()).unwrap();
        assert!(
            !buffer.is_binary(),
            "force_text large-file load must not flag the buffer binary"
        );
    }

    /// Issue #3142: a large *binary* file opens lazily, like large text. Read
    /// whole it cost ~1.2x its size resident and froze the editor thread for
    /// the read plus the line scan — an 18-second freeze on a 2 GB zip.
    #[test]
    fn test_load_large_binary_file_is_lazy() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("large.bin");

        // NUL bytes and control codes: binary by any detector, and long
        // enough that the 8 KB detection sample is only part of it.
        let mut data = Vec::new();
        for i in 0..20_000u32 {
            data.extend_from_slice(&[0x00, 0x01, 0x02, (i % 251) as u8]);
        }
        File::create(&file_path).unwrap().write_all(&data).unwrap();

        let buffer = TextBuffer::load_from_file_for_editing(&file_path, 1024, test_fs()).unwrap();

        assert!(buffer.is_binary(), "NUL bytes must trip binary detection");
        assert!(buffer.file_kind.is_large_file());
        assert_eq!(buffer.total_bytes(), data.len());
        assert!(
            !buffer.buffers[0].is_loaded(),
            "a large binary file must not be read into memory at open"
        );
        assert_eq!(
            buffer.line_count(),
            None,
            "no line index is built at open either"
        );
    }

    /// The lazy binary buffer still serves its bytes verbatim once something
    /// asks for them — the read just moved to where the viewport needs it.
    #[test]
    fn test_large_binary_file_reads_back_verbatim() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("large.bin");

        let data: Vec<u8> = (0..40_000u32).map(|i| (i % 256) as u8).collect();
        File::create(&file_path).unwrap().write_all(&data).unwrap();

        let mut buffer =
            TextBuffer::load_from_file_for_editing(&file_path, 1024, test_fs()).unwrap();
        assert!(buffer.is_binary());

        assert_eq!(buffer.get_text_range_mut(0, 64).unwrap(), data[..64]);
        assert_eq!(
            buffer.get_text_range_mut(30_000, 1_000).unwrap(),
            data[30_000..31_000]
        );
    }

    /// A *small* binary file keeps the eager path: cheap to read, and the line
    /// index it gets is what puts real line numbers in the gutter.
    #[test]
    fn test_small_binary_file_still_loads_eagerly() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("small.bin");

        let data = b"\x00\x01\x02binary\x00content\n";
        File::create(&file_path).unwrap().write_all(data).unwrap();

        let buffer = TextBuffer::load_from_file_for_editing(
            &file_path,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        )
        .unwrap();

        assert!(buffer.is_binary());
        assert!(!buffer.file_kind.is_large_file());
        assert!(buffer.buffers[0].is_loaded());
    }

    #[test]
    fn test_load_large_file_lazy_loading() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("large.txt");

        // Create a "large" file by using a small threshold
        let test_data = b"hello\nworld\ntest";
        File::create(&file_path)
            .unwrap()
            .write_all(test_data)
            .unwrap();

        // Load with threshold of 10 bytes (file is 17 bytes, so it's "large")
        let buffer = TextBuffer::load_from_file(&file_path, 10, test_fs()).unwrap();

        // Should be in large_file mode
        assert!(buffer.file_kind.is_large_file());
        assert_eq!(buffer.total_bytes(), test_data.len());

        // Should NOT have line indexing
        assert_eq!(buffer.line_count(), None);

        // The buffer should be unloaded
        assert!(!buffer.buffers[0].is_loaded());
        assert_eq!(buffer.buffers[0].get_data(), None);
    }

    /// Test that reproduces issue #657: Search on large plain text files
    ///
    /// The bug: When a large file is opened with lazy loading, buffer.to_string()
    /// returns None because some buffers are unloaded. This causes search to fail
    /// with "Buffer not fully loaded" error.
    ///
    /// The fix: Use get_text_range_mut() which loads the buffer on demand.
    #[test]
    fn test_issue_657_search_on_large_file_unloaded_buffer() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("large_search_test.txt");

        // Create test content with a searchable string
        let test_data = b"line1\nline2\nSEARCH_TARGET\nline4\nline5";
        File::create(&file_path)
            .unwrap()
            .write_all(test_data)
            .unwrap();

        // Load with small threshold to force lazy loading
        let mut buffer = TextBuffer::load_from_file(&file_path, 10, test_fs()).unwrap();

        // Verify we're in large file mode with unloaded buffer
        assert!(
            buffer.file_kind.is_large_file(),
            "Buffer should be in large file mode"
        );
        assert!(
            !buffer.buffers[0].is_loaded(),
            "Buffer should be unloaded initially"
        );

        // REPRODUCE THE BUG: to_string() returns None for unloaded buffers
        // This is what the old perform_search() code did, causing the error
        assert!(
            buffer.to_string().is_none(),
            "BUG REPRODUCED: to_string() returns None for unloaded buffer"
        );

        // THE FIX: get_text_range_mut() loads the buffer on demand
        let total_bytes = buffer.len();
        let content = buffer.get_text_range_mut(0, total_bytes).unwrap();
        let content_str = String::from_utf8_lossy(&content);

        // Verify the content is now available and contains our search target
        assert!(
            content_str.contains("SEARCH_TARGET"),
            "FIX WORKS: get_text_range_mut() loaded the buffer and found the search target"
        );

        // After loading, to_string() should also work
        assert!(
            buffer.to_string().is_some(),
            "After get_text_range_mut(), to_string() should work"
        );
    }

    #[test]
    fn test_large_file_threshold_boundary() {
        let temp_dir = TempDir::new().unwrap();

        // Test exactly at threshold
        let file_path = temp_dir.path().join("at_threshold.txt");
        let test_data = vec![b'x'; 100];
        File::create(&file_path)
            .unwrap()
            .write_all(&test_data)
            .unwrap();

        // Load with threshold of 100 bytes - should be large file (>= threshold)
        let buffer = TextBuffer::load_from_file(&file_path, 100, test_fs()).unwrap();
        assert!(buffer.file_kind.is_large_file());

        // Test just below threshold
        let file_path2 = temp_dir.path().join("below_threshold.txt");
        let test_data2 = vec![b'x'; 99];
        File::create(&file_path2)
            .unwrap()
            .write_all(&test_data2)
            .unwrap();

        // Load with threshold of 100 bytes - should be small file (< threshold)
        let buffer2 = TextBuffer::load_from_file(&file_path2, 100, test_fs()).unwrap();
        assert!(!buffer2.file_kind.is_large_file());
    }

    #[test]
    fn test_small_file_under_threshold_not_large() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("test.txt");

        // Create a small file
        File::create(&file_path)
            .unwrap()
            .write_all(b"hello")
            .unwrap();

        // A file well under the threshold loads eagerly (not large-file mode).
        let buffer = TextBuffer::load_from_file(
            &file_path,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        )
        .unwrap();
        assert!(!buffer.file_kind.is_large_file());
    }

    #[test]
    fn test_large_file_has_correct_piece_tree_structure() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("large.txt");

        let test_data = b"hello world";
        File::create(&file_path)
            .unwrap()
            .write_all(test_data)
            .unwrap();

        // Load as large file
        let buffer = TextBuffer::load_from_file(&file_path, 5, test_fs()).unwrap();

        // Should have correct total bytes
        assert_eq!(buffer.total_bytes(), test_data.len());

        // Should have 1 buffer
        assert_eq!(buffer.buffers.len(), 1);

        // Buffer should be unloaded
        assert!(!buffer.buffers[0].is_loaded());
    }

    #[test]
    fn test_empty_large_file() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("empty.txt");

        // Create an empty file
        File::create(&file_path).unwrap();

        // Empty file, loaded via the normal threshold-based loader.
        let buffer = TextBuffer::load_from_file(
            &file_path,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        )
        .unwrap();

        // Empty file is handled gracefully
        assert_eq!(buffer.total_bytes(), 0);
        assert!(buffer.is_empty());
    }

    #[test]
    fn test_large_file_basic_api_operations() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("large_test.txt");

        // Create a test file with known content
        let test_data = b"line1\nline2\nline3\nline4\n";
        File::create(&file_path)
            .unwrap()
            .write_all(test_data)
            .unwrap();

        // Load as large file (use small threshold to trigger large file mode)
        let mut buffer = TextBuffer::load_from_file(&file_path, 10, test_fs()).unwrap();

        // Verify it's in large file mode
        assert!(buffer.file_kind.is_large_file());
        assert_eq!(buffer.line_count(), None); // No line indexing

        // Test basic access functions
        assert_eq!(buffer.total_bytes(), test_data.len());
        assert!(!buffer.is_empty());
        assert_eq!(buffer.len(), test_data.len());

        // Test reading operations using get_text_range_mut (lazy loads on demand)
        let range_result = buffer.get_text_range_mut(0, 5).unwrap();
        assert_eq!(range_result, b"line1");

        let range_result2 = buffer.get_text_range_mut(6, 5).unwrap();
        assert_eq!(range_result2, b"line2");

        // Test get_all_text (via get_text_range after lazy loading)
        let all_text = buffer.get_all_text().unwrap();
        assert_eq!(all_text, test_data);

        // Test slice_bytes method
        assert_eq!(buffer.slice_bytes(0..5), b"line1");

        // Test basic editing operations
        // Insert at offset 0
        buffer.insert_bytes(0, b"prefix_".to_vec());
        assert_eq!(buffer.total_bytes(), test_data.len() + 7);
        assert!(buffer.is_modified());

        // Verify the insertion worked
        let text_after_insert = buffer.get_all_text().unwrap();
        assert_eq!(&text_after_insert[0..7], b"prefix_");
        assert_eq!(&text_after_insert[7..12], b"line1");

        // Delete some bytes
        buffer.delete_bytes(0, 7);
        assert_eq!(buffer.total_bytes(), test_data.len());

        // Verify deletion worked - should be back to original
        let text_after_delete = buffer.get_all_text().unwrap();
        assert_eq!(text_after_delete, test_data);

        // Insert at end
        let end_offset = buffer.total_bytes();
        buffer.insert_bytes(end_offset, b"suffix".to_vec());
        assert_eq!(buffer.total_bytes(), test_data.len() + 6);

        // Verify end insertion
        let final_text = buffer.get_all_text().unwrap();
        assert!(final_text.ends_with(b"suffix"));
        assert_eq!(&final_text[0..test_data.len()], test_data);

        // Test offset_to_position
        // Note: Without line indexing, position tracking is limited
        // but byte-level operations still work
        let pos = buffer.offset_to_position(0).unwrap();
        assert_eq!(pos.column, 0);

        // Test position_to_offset
        let offset = buffer.position_to_offset(Position { line: 0, column: 0 });
        assert_eq!(offset, 0);

        // Test replace operations
        let replace_result = buffer.replace_range(0..5, "START");
        assert!(replace_result);

        let text_after_replace = buffer.get_all_text().unwrap();
        assert!(text_after_replace.starts_with(b"START"));
    }

    #[test]
    fn test_large_file_chunk_based_loading() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("huge.txt");

        // Create a file larger than LOAD_CHUNK_SIZE (1MB)
        // We'll create a 3MB file with a repeating pattern so we can verify chunks
        let chunk_size = LOAD_CHUNK_SIZE; // 1MB
        let file_size = chunk_size * 3; // 3MB

        // Pattern: "AAAA...AAAA" (1MB of A's), "BBBB...BBBB" (1MB of B's), "CCCC...CCCC" (1MB of C's)
        let mut file = File::create(&file_path).unwrap();
        file.write_all(&vec![b'A'; chunk_size]).unwrap();
        file.write_all(&vec![b'B'; chunk_size]).unwrap();
        file.write_all(&vec![b'C'; chunk_size]).unwrap();
        file.flush().unwrap();

        // Load as large file (use threshold of 1 byte to ensure large file mode)
        let mut buffer = TextBuffer::load_from_file(&file_path, 1, test_fs()).unwrap();

        // Verify it's in large file mode
        assert!(buffer.file_kind.is_large_file());
        assert_eq!(buffer.total_bytes(), file_size);

        // Buffer should be unloaded initially
        assert!(!buffer.buffers[0].is_loaded());

        // Read from the first chunk (should load only first 1MB)
        let first_chunk_data = buffer.get_text_range_mut(0, 1024).unwrap();
        assert_eq!(first_chunk_data.len(), 1024);
        assert!(first_chunk_data.iter().all(|&b| b == b'A'));

        // Read from the middle chunk (offset = 1MB, should load second 1MB)
        let second_chunk_data = buffer.get_text_range_mut(chunk_size, 1024).unwrap();
        assert_eq!(second_chunk_data.len(), 1024);
        assert!(second_chunk_data.iter().all(|&b| b == b'B'));

        // Read from the last chunk (offset = 2MB, should load third 1MB)
        let third_chunk_data = buffer.get_text_range_mut(chunk_size * 2, 1024).unwrap();
        assert_eq!(third_chunk_data.len(), 1024);
        assert!(third_chunk_data.iter().all(|&b| b == b'C'));

        // Verify we can read across chunk boundaries
        // Read from middle of first chunk to middle of second chunk
        let cross_chunk_offset = chunk_size - 512;
        let cross_chunk_data = buffer.get_text_range_mut(cross_chunk_offset, 1024).unwrap();
        assert_eq!(cross_chunk_data.len(), 1024);
        // First 512 bytes should be 'A', next 512 bytes should be 'B'
        assert!(cross_chunk_data[..512].iter().all(|&b| b == b'A'));
        assert!(cross_chunk_data[512..].iter().all(|&b| b == b'B'));

        // After chunk-based loading, verify the piece tree has been split
        // The number of buffers should be greater than 1 (original + chunks)
        assert!(
            buffer.buffers.len() > 1,
            "Expected multiple buffers after chunk-based loading, got {}",
            buffer.buffers.len()
        );

        // Test that editing still works after chunk-based loading
        buffer.insert_bytes(0, b"PREFIX".to_vec());
        assert_eq!(buffer.total_bytes(), file_size + 6);

        let after_insert = buffer.get_text_range_mut(0, 6).unwrap();
        assert_eq!(after_insert, b"PREFIX");

        // Verify the original data is still there after the prefix
        let after_prefix = buffer.get_text_range_mut(6, 10).unwrap();
        assert!(after_prefix.iter().all(|&b| b == b'A'));

        // Most importantly: validate the entire buffer content matches the original file
        // Create a fresh buffer to read the original file
        let mut buffer2 = TextBuffer::load_from_file(&file_path, 1, test_fs()).unwrap();

        // Read the entire file in chunks and verify each chunk
        let chunk_read_size = 64 * 1024; // Read in 64KB chunks for efficiency
        let mut offset = 0;
        while offset < file_size {
            let bytes_to_read = chunk_read_size.min(file_size - offset);
            let chunk_data = buffer2.get_text_range_mut(offset, bytes_to_read).unwrap();

            // Determine which section of the file we're reading
            let first_mb_end = chunk_size;
            let second_mb_end = chunk_size * 2;

            // Validate the data based on which MB section we're in
            for (i, &byte) in chunk_data.iter().enumerate() {
                let file_offset = offset + i;
                let expected = if file_offset < first_mb_end {
                    b'A'
                } else if file_offset < second_mb_end {
                    b'B'
                } else {
                    b'C'
                };
                assert_eq!(
                    byte, expected,
                    "Mismatch at file offset {}: expected {}, got {}",
                    file_offset, expected as char, byte as char
                );
            }

            offset += bytes_to_read;
        }
    }

    /// Test that save_to_file works correctly with partially loaded large files
    /// This is a regression test for a bug where saving would silently produce
    /// an empty file if any buffer regions were still unloaded.
    #[test]
    fn test_large_file_incremental_save() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("large_save_test.txt");

        // Create a small file but use tiny threshold to trigger large file mode
        let chunk_size = 1000; // 1KB chunks
        let file_size = chunk_size * 2; // 2KB total

        let mut file = File::create(&file_path).unwrap();
        // First half: 'A' repeated
        file.write_all(&vec![b'A'; chunk_size]).unwrap();
        // Second half: 'B' repeated
        file.write_all(&vec![b'B'; chunk_size]).unwrap();
        file.flush().unwrap();

        // Load as large file (threshold of 100 bytes)
        let mut buffer = TextBuffer::load_from_file(&file_path, 100, test_fs()).unwrap();
        assert!(buffer.file_kind.is_large_file());
        assert_eq!(buffer.total_bytes(), file_size);

        // Only read from the beginning - this loads only a small region
        let first_bytes = buffer.get_text_range_mut(0, 50).unwrap();
        assert!(first_bytes.iter().all(|&b| b == b'A'));

        // Make an edit at the beginning
        buffer.insert_bytes(0, b"PREFIX_".to_vec());

        // Save to a new file (to avoid issues with reading while writing same file)
        let save_path = temp_dir.path().join("saved.txt");
        buffer
            .save_to_file(&save_path, &temp_dir.path().join("recovery"))
            .unwrap();

        // Verify the saved file
        let saved_content = std::fs::read(&save_path).unwrap();

        // Check total size: original + "PREFIX_" (7 bytes)
        assert_eq!(
            saved_content.len(),
            file_size + 7,
            "Saved file should be {} bytes, got {}",
            file_size + 7,
            saved_content.len()
        );

        // Check prefix
        assert_eq!(&saved_content[..7], b"PREFIX_", "Should start with PREFIX_");

        // Check that first chunk (after prefix) contains A's
        assert!(
            saved_content[7..100].iter().all(|&b| b == b'A'),
            "First chunk after prefix should be A's"
        );

        // Check that second chunk contains B's (this was unloaded!)
        let second_chunk_start = 7 + chunk_size;
        assert!(
            saved_content[second_chunk_start..second_chunk_start + 100]
                .iter()
                .all(|&b| b == b'B'),
            "Second chunk should be B's (was unloaded, should be preserved)"
        );
    }

    /// Test that save_to_file handles edits at multiple positions
    #[test]
    fn test_large_file_save_with_multiple_edits() {
        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("multi_edit.txt");

        // Create a ~5KB file with numbered lines for easier verification
        let mut content = Vec::new();
        for i in 0..100 {
            content.extend_from_slice(
                format!("Line {:04}: padding to make it longer\n", i).as_bytes(),
            );
        }
        let original_len = content.len();
        std::fs::write(&file_path, &content).unwrap();

        // Load as large file (threshold of 500 bytes)
        let mut buffer = TextBuffer::load_from_file(&file_path, 500, test_fs()).unwrap();
        assert!(
            buffer.line_count().is_none(),
            "Should be in large file mode"
        );

        // Edit at the beginning
        buffer.insert_bytes(0, b"[START]".to_vec());

        // Edit somewhere in the middle (load that region first)
        let mid_offset = original_len / 2;
        let _mid_bytes = buffer.get_text_range_mut(mid_offset + 7, 10).unwrap(); // +7 for our insert
        buffer.insert_bytes(mid_offset + 7, b"[MIDDLE]".to_vec());

        // Save
        let save_path = temp_dir.path().join("multi_edit_saved.txt");
        buffer
            .save_to_file(&save_path, &temp_dir.path().join("recovery"))
            .unwrap();

        // Verify
        let saved = std::fs::read_to_string(&save_path).unwrap();

        assert!(
            saved.starts_with("[START]Line 0000"),
            "Should start with our edit"
        );
        assert!(saved.contains("[MIDDLE]"), "Should contain middle edit");
        assert!(saved.contains("Line 0099"), "Should preserve end of file");

        // Verify total length
        let expected_len = original_len + 7 + 8; // [START] + [MIDDLE]
        assert_eq!(
            saved.len(),
            expected_len,
            "Length should be original + edits"
        );
    }
}

// ===== Offset to Position Tests =====
// These tests focus on the offset_to_position correctness

#[test]
fn test_offset_to_position_simple() {
    // Create a buffer with known line structure
    // Line 0: "a\n" (bytes 0-1, newline at 1)
    // Line 1: "b\n" (bytes 2-3, newline at 3)
    // Line 2: "c\n" (bytes 4-5, newline at 5)
    // Line 3: "d" (bytes 6, no newline)
    let content = b"a\nb\nc\nd";
    let buffer = TextBuffer::from_bytes(content.to_vec(), test_fs());

    // Verify specific positions
    let pos = buffer
        .offset_to_position(0)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 0, "Byte 0 should be on line 0");
    assert_eq!(pos.column, 0);

    let pos = buffer
        .offset_to_position(1)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 0, "Byte 1 (newline) should be on line 0");
    assert_eq!(pos.column, 1);

    let pos = buffer
        .offset_to_position(2)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 1, "Byte 2 should be on line 1");
    assert_eq!(pos.column, 0);

    let pos = buffer
        .offset_to_position(3)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 1, "Byte 3 (newline) should be on line 1");
    assert_eq!(pos.column, 1);

    let pos = buffer
        .offset_to_position(4)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 2, "Byte 4 should be on line 2");
    assert_eq!(pos.column, 0);

    let pos = buffer
        .offset_to_position(6)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 3, "Byte 6 should be on line 3");
    assert_eq!(pos.column, 0);
}

#[test]
fn test_offset_to_position_after_insert() {
    // Start with simple content
    let mut buffer = TextBuffer::from_bytes(b"a\nb\n".to_vec(), test_fs());

    // Insert at position 2 (start of line 1)
    buffer.insert_at_position(Position { line: 1, column: 0 }, b"x\n".to_vec());

    // After insert, buffer should be: "a\nx\nb\n"
    // Line 0: "a\n" (bytes 0-1)
    // Line 1: "x\n" (bytes 2-3)
    // Line 2: "b\n" (bytes 4-5)

    let pos = buffer
        .offset_to_position(0)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 0, "Byte 0 should still be on line 0");

    let pos = buffer
        .offset_to_position(2)
        .expect("small buffer should have line metadata");
    assert_eq!(
        pos.line, 1,
        "Byte 2 (start of inserted line) should be on line 1"
    );

    let pos = buffer
        .offset_to_position(4)
        .expect("small buffer should have line metadata");
    assert_eq!(
        pos.line, 2,
        "Byte 4 (start of 'b') should be on line 2 after insert"
    );
}

#[test]
fn test_offset_to_position_empty_lines() {
    // Test with empty lines: "\n\n\n"
    let buffer = TextBuffer::from_bytes(b"\n\n\n".to_vec(), test_fs());

    // Line 0: "\n" (byte 0)
    // Line 1: "\n" (byte 1)
    // Line 2: "\n" (byte 2)
    // Line 3: "" (empty, after last newline)

    let pos = buffer
        .offset_to_position(0)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 0, "Byte 0 should be on line 0");

    let pos = buffer
        .offset_to_position(1)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 1, "Byte 1 should be on line 1");

    let pos = buffer
        .offset_to_position(2)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 2, "Byte 2 should be on line 2");

    let pos = buffer
        .offset_to_position(3)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 3, "Byte 3 (EOF) should be on line 3");
}

#[test]
fn test_offset_to_position_long_lines() {
    // Test with long lines to ensure it's not just line counting
    let mut content = Vec::new();
    content.extend_from_slice(b"aaaaaaaaaa\n"); // Line 0: 11 bytes (10 'a's + newline)
    content.extend_from_slice(b"bbbbbbbbbb\n"); // Line 1: 11 bytes
    content.extend_from_slice(b"cccccccccc"); // Line 2: 10 bytes (no newline)

    let buffer = TextBuffer::from_bytes(content.clone(), test_fs());

    // Test positions at start of each line
    let pos = buffer
        .offset_to_position(0)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 0, "Byte 0 should be on line 0");
    assert_eq!(pos.column, 0);

    let pos = buffer
        .offset_to_position(11)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 1, "Byte 11 (start of line 1) should be on line 1");
    assert_eq!(pos.column, 0);

    let pos = buffer
        .offset_to_position(22)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 2, "Byte 22 (start of line 2) should be on line 2");
    assert_eq!(pos.column, 0);

    // Test mid-line positions
    let pos = buffer
        .offset_to_position(5)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 0, "Byte 5 should be on line 0");
    assert_eq!(pos.column, 5);

    let pos = buffer
        .offset_to_position(16)
        .expect("small buffer should have line metadata");
    assert_eq!(pos.line, 1, "Byte 16 should be on line 1");
    assert_eq!(pos.column, 5);
}

#[test]
fn test_line_iterator_with_offset_to_position() {
    // This combines line iterator with offset_to_position to find issues
    let mut buffer = TextBuffer::from_bytes(b"line0\nline1\nline2\n".to_vec(), test_fs());

    // Test creating line iterator at various positions
    for byte_pos in 0..=buffer.len() {
        let iter = buffer.line_iterator(byte_pos, 80);
        let iter_pos = iter.current_position();
        let expected_line = buffer
            .offset_to_position(byte_pos)
            .expect("small buffer should have line metadata")
            .line;
        let expected_line_start = buffer.position_to_offset(Position {
            line: expected_line,
            column: 0,
        });

        assert_eq!(
            iter_pos, expected_line_start,
            "LineIterator at byte {} should position at line start {} but got {}",
            byte_pos, expected_line_start, iter_pos
        );
    }
}

#[test]
fn test_piece_tree_line_count_after_insert() {
    // Debug the piece tree structure after insert
    let mut buffer = TextBuffer::from_bytes(b"a\nb\n".to_vec(), test_fs());

    // Insert at line 1, column 0
    buffer.insert_at_position(Position { line: 1, column: 0 }, b"x\n".to_vec());

    // Manually verify line counts
    let content = buffer.slice_bytes(0..buffer.len());
    let newline_count = content.iter().filter(|&&b| b == b'\n').count();
    let expected_line_count = newline_count + 1;
    let actual_line_count = buffer.line_count();

    assert_eq!(
        actual_line_count,
        Some(expected_line_count),
        "Line count mismatch after insert"
    );
}

#[test]
fn test_position_to_lsp_position_after_modification() {
    // This test demonstrates a bug in the piece tree's offset_to_position
    // where column calculation is incorrect after buffer modifications.
    // The position_to_lsp_position function works around this by using
    // line_start_offset to calculate the column correctly.

    // Initial content: "fn foo(val: i32) {\n    val + 1\n}\n"
    let initial = b"fn foo(val: i32) {\n    val + 1\n}\n";
    let mut buffer = TextBuffer::from_bytes(initial.to_vec(), test_fs());

    // Verify initial positions work correctly
    // Position 23 is 'v' of second "val" on line 1
    let (line, char) = buffer.position_to_lsp_position(23);
    assert_eq!(line, 1, "Initial: position 23 should be on line 1");
    assert_eq!(char, 4, "Initial: position 23 should be at char 4");

    // Simulate rename: delete "val" at position 23 (line 1, char 4) and insert "value"
    // Position 23 = line 1, char 4; Position 26 = line 1, char 7
    buffer.delete_range(
        Position { line: 1, column: 4 },
        Position { line: 1, column: 7 },
    );
    buffer.insert_bytes(23, b"value".to_vec()); // Insert "value"

    // Also rename the first occurrence
    // Position 7 = line 0, char 7; Position 10 = line 0, char 10
    buffer.delete_range(
        Position { line: 0, column: 7 },
        Position {
            line: 0,
            column: 10,
        },
    );
    buffer.insert_bytes(7, b"value".to_vec()); // Insert "value"

    // Buffer is now: "fn foo(value: i32) {\n    value + 1\n}\n"
    let content = String::from_utf8_lossy(&buffer.get_all_text().unwrap()).to_string();
    assert_eq!(content, "fn foo(value: i32) {\n    value + 1\n}\n");

    // Position 25 is now 'v' of second "value" on line 1
    // Line 0: "fn foo(value: i32) {\n" = 21 chars (positions 0-20)
    // Line 1: "    value + 1\n" starts at position 21
    // Position 25 = 21 + 4 = line 1, char 4

    // The workaround in position_to_lsp_position should give correct result
    let (line, char) = buffer.position_to_lsp_position(25);
    assert_eq!(
        line, 1,
        "After modification: position 25 should be on line 1"
    );
    assert_eq!(
        char, 4,
        "After modification: position 25 should be at char 4"
    );

    // Also verify position 21 (start of line 1) works
    let (line, char) = buffer.position_to_lsp_position(21);
    assert_eq!(line, 1, "Position 21 should be on line 1");
    assert_eq!(char, 0, "Position 21 should be at char 0 (start of line)");
}

#[test]
fn test_detect_crlf() {
    assert_eq!(
        super::format::detect_line_ending(b"hello\r\nworld\r\n"),
        LineEnding::CRLF
    );
}

#[test]
fn test_detect_lf() {
    assert_eq!(
        super::format::detect_line_ending(b"hello\nworld\n"),
        LineEnding::LF
    );
}

#[test]
fn test_normalize_crlf() {
    let input = b"hello\r\nworld\r\n".to_vec();
    let output = super::format::normalize_line_endings(input);
    assert_eq!(output, b"hello\nworld\n");
}

#[test]
fn test_normalize_empty() {
    let input = Vec::new();
    let output = super::format::normalize_line_endings(input);
    assert_eq!(output, Vec::<u8>::new());
}

// ===== Classic-Mac (CR) line-ending support (issue #2736) =====

#[test]
fn test_detect_cr() {
    assert_eq!(
        super::format::detect_line_ending(b"Line 1\rLine 2\rLine 3\r"),
        LineEnding::CR
    );
}

#[test]
fn test_line_ending_insertion_str_vs_as_str() {
    // The in-memory line model splits on `\n`, so CR must *insert* a bare
    // `\n` (normalized form) even though its on-disk representation is `\r`.
    assert_eq!(LineEnding::LF.insertion_str(), "\n");
    assert_eq!(LineEnding::CRLF.insertion_str(), "\r\n");
    assert_eq!(LineEnding::CR.insertion_str(), "\n");
    // On-disk representation is unchanged.
    assert_eq!(LineEnding::CR.as_str(), "\r");
}

#[test]
fn test_cr_file_splits_into_lines_on_load() {
    // A Classic-Mac file must split into rows (not render as one line
    // full of <0D> glyphs) — issue #2736, existing-file case.
    let buffer = TextBuffer::from_bytes(b"Line 1\rLine 2\rLine 3".to_vec(), test_fs());
    assert_eq!(buffer.line_ending(), LineEnding::CR);
    assert_eq!(buffer.line_count(), Some(3));
    // Internally normalized to `\n`; no literal CR survives to render.
    let text = buffer.get_all_text().unwrap();
    assert_eq!(&text, b"Line 1\nLine 2\nLine 3");
    assert!(
        !text.contains(&b'\r'),
        "CR file must not keep a literal \\r in the buffer"
    );
}

#[test]
fn test_cr_only_separators_split_into_blank_rows() {
    // `printf '\r\r'` is two CR separators -> three (empty) rows.
    let buffer = TextBuffer::from_bytes(b"\r\r".to_vec(), test_fs());
    assert_eq!(buffer.line_ending(), LineEnding::CR);
    assert_eq!(&buffer.get_all_text().unwrap(), b"\n\n");
    assert_eq!(buffer.line_count(), Some(3));
}

#[test]
fn test_cr_file_roundtrips_on_save() {
    use tempfile::TempDir;

    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("classic_mac.txt");
    std::fs::write(&file_path, b"Line 1\rLine 2\rLine 3\r").unwrap();

    // Open for editing: a genuine Classic-Mac file is normalized to `\n`
    // so it splits into rows (the plain `load_from_file` preserves bytes).
    let mut buffer = TextBuffer::load_from_file_for_editing(
        &file_path,
        crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
        test_fs(),
    )
    .unwrap();
    assert_eq!(buffer.line_ending(), LineEnding::CR);
    // 3 CR separators -> 3 `\n` -> 4 rows (trailing empty line).
    assert_eq!(buffer.line_count(), Some(4));

    // Saving an unchanged CR buffer must write `\r`, never `\n`.
    buffer
        .save_to_file(&file_path, &temp_dir.path().join("recovery"))
        .unwrap();
    let saved = std::fs::read(&file_path).unwrap();
    assert_eq!(&saved, b"Line 1\rLine 2\rLine 3\r");
    assert!(
        !saved.contains(&b'\n'),
        "CR file must not gain LF bytes on save; got {saved:?}"
    );
}

#[test]
fn test_cr_enter_inserts_row_and_saves_cr() {
    use tempfile::TempDir;

    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("cr_edit.txt");
    std::fs::write(&file_path, b"Line 1\rLine 2").unwrap();

    let mut buffer = TextBuffer::load_from_file_for_editing(
        &file_path,
        crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
        test_fs(),
    )
    .unwrap();
    assert_eq!(buffer.line_ending(), LineEnding::CR);
    assert_eq!(buffer.line_count(), Some(2));

    // Simulate pressing Enter at end of "Line 1" (offset 6). Enter inserts
    // the buffer's insertion_str, which for CR is a bare `\n`.
    let ending = buffer.line_ending().insertion_str().to_string();
    buffer.insert(6, &ending);
    assert_eq!(
        buffer.line_count(),
        Some(3),
        "Enter in a CR buffer must create a new row"
    );

    buffer
        .save_to_file(&file_path, &temp_dir.path().join("recovery"))
        .unwrap();
    let saved = std::fs::read(&file_path).unwrap();
    assert_eq!(&saved, b"Line 1\r\rLine 2");
}

#[test]
fn test_new_buffer_default_cr_saves_cr_separators() {
    // Brand-new buffer created with default_line_ending = CR must save its
    // rows with `\r` separators — issue #2736, new-file case.
    use tempfile::TempDir;

    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("new_cr.txt");

    let mut buffer = TextBuffer::empty(test_fs());
    buffer.set_default_line_ending(LineEnding::CR);
    assert_eq!(buffer.line_ending(), LineEnding::CR);
    assert!(!buffer.is_modified());

    let ending = buffer.line_ending().insertion_str().to_string();
    buffer.insert(0, &format!("line one{ending}line two"));
    // The buffer split into two rows despite being CR mode.
    assert_eq!(buffer.line_count(), Some(2));

    buffer
        .save_to_file(&file_path, &temp_dir.path().join("recovery"))
        .unwrap();
    let saved = std::fs::read(&file_path).unwrap();
    assert_eq!(&saved, b"line one\rline two");
}

#[test]
fn test_lf_and_crlf_load_unchanged() {
    // Regression guard: the CR normalization must not touch LF/CRLF files.
    let lf = TextBuffer::from_bytes(b"a\nb\n".to_vec(), test_fs());
    assert_eq!(lf.line_ending(), LineEnding::LF);
    assert_eq!(&lf.get_all_text().unwrap(), b"a\nb\n");

    let crlf = TextBuffer::from_bytes(b"a\r\nb\r\n".to_vec(), test_fs());
    assert_eq!(crlf.line_ending(), LineEnding::CRLF);
    // CRLF keeps its raw `\r` bytes in the buffer.
    assert_eq!(&crlf.get_all_text().unwrap(), b"a\r\nb\r\n");
}

/// Regression test: get_all_text() returns empty for large files with unloaded regions
///
/// This was the root cause of a bug where recovery auto-save would save 0 bytes
/// for large files, causing data loss on crash recovery.
///
/// The fix is to use get_text_range_mut() which handles lazy loading.
#[test]
fn test_get_all_text_returns_empty_for_unloaded_buffers() {
    use tempfile::TempDir;
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("large_test.txt");

    // Create a 50KB file
    let original_content = "X".repeat(50_000);
    std::fs::write(&file_path, &original_content).unwrap();

    // Load with small threshold to trigger large file mode
    let mut buffer = TextBuffer::load_from_file(&file_path, 1024, test_fs()).unwrap();
    assert!(
        buffer.file_kind.is_large_file(),
        "Should be in large file mode"
    );
    assert!(!buffer.buffers[0].is_loaded(), "Buffer should be unloaded");

    // Make a small edit
    buffer.insert_bytes(0, b"EDITED: ".to_vec());

    // get_all_text() now returns None for unloaded buffers instead of empty
    // This is the correct behavior - it signals that content is not available
    let content_immutable = buffer.get_all_text();

    // get_all_text() returns None because it uses get_text_range() which
    // returns None for unloaded regions
    assert!(
        content_immutable.is_none(),
        "get_all_text() should return None for large files with unloaded regions. \
             Got Some({} bytes) instead of None.",
        content_immutable.as_ref().map(|c| c.len()).unwrap_or(0)
    );

    // CORRECT BEHAVIOR: get_text_range_mut() handles lazy loading
    let total = buffer.total_bytes();
    let content_lazy = buffer.get_text_range_mut(0, total).unwrap();
    assert_eq!(
        content_lazy.len(),
        50_000 + 8,
        "get_text_range_mut() should return all content with lazy loading"
    );
    assert!(
        String::from_utf8_lossy(&content_lazy).starts_with("EDITED: "),
        "Content should start with our edit"
    );
}

/// A save records the size and SHA-256 of what it wrote, up to the
/// large-file threshold the buffer was built with; above it, nothing:
/// the changed-on-disk check doesn't compare files that big, so hashing
/// them would be wasted (issue #3380).
#[test]
fn test_save_fingerprints_only_up_to_the_large_file_threshold() {
    use crate::model::filesystem::ContentDigest;
    let temp_dir = tempfile::TempDir::new().unwrap();
    let recovery_dir = temp_dir.path().join("recovery");
    let file_path = temp_dir.path().join("notes.txt");

    let mut buffer = TextBuffer::new_with_path(16, test_fs(), file_path.clone());
    buffer.insert(0, "sixteen bytes!!\n");
    buffer.save(&recovery_dir).unwrap();
    assert_eq!(
        buffer.saved_content(),
        Some(ContentDigest::of(b"sixteen bytes!!\n"))
    );

    buffer.insert(0, "+");
    buffer.save(&recovery_dir).unwrap();
    assert_eq!(std::fs::read(&file_path).unwrap().len(), 17);
    assert_eq!(buffer.saved_content(), None);

    // Loaded under the threshold: fingerprinted up to it, not over it.
    let mut buffer = TextBuffer::load_from_file(&file_path, 20, test_fs()).unwrap();
    buffer.insert(0, "mo");
    buffer.save(&recovery_dir).unwrap();
    assert_eq!(std::fs::read(&file_path).unwrap().len(), 19);
    assert!(buffer.saved_content().is_some());
    buffer.insert(0, "re");
    buffer.save(&recovery_dir).unwrap();
    assert_eq!(std::fs::read(&file_path).unwrap().len(), 21);
    assert_eq!(buffer.saved_content(), None);
}

/// A buffer built from bytes (a restored workspace file) is capped the same
/// way once given the threshold.
#[test]
fn test_threshold_given_after_construction_caps_the_fingerprint() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let recovery_dir = temp_dir.path().join("recovery");
    let file_path = temp_dir.path().join("notes.txt");

    let mut buffer = TextBuffer::from_bytes(b"ten bytes\n".to_vec(), test_fs());
    buffer.set_file_path(file_path.clone());
    buffer.set_large_file_threshold(9);
    buffer.insert(0, "+");
    buffer.save(&recovery_dir).unwrap();
    assert_eq!(buffer.saved_content(), None);
}

/// A large file loaded whole because of its encoding (the confirmed load)
/// saves without Copy ops; above the threshold it was loaded with, the save
/// records no fingerprint, and below it, one.
#[test]
fn test_confirmed_full_load_fingerprints_only_up_to_the_threshold() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let recovery_dir = temp_dir.path().join("recovery");
    let file_path = temp_dir.path().join("notes.txt");
    // UTF-16LE with a BOM: not UTF-8, so loaded whole and re-encoded on save.
    let utf16 = |text: &str| -> Vec<u8> {
        let mut bytes = vec![0xFF, 0xFE];
        bytes.extend(text.encode_utf16().flat_map(u16::to_le_bytes));
        bytes
    };
    let save_edited = |threshold: usize| {
        std::fs::write(&file_path, utf16("hello\n")).unwrap();
        let mut buffer =
            TextBuffer::load_large_file_confirmed(&file_path, threshold, test_fs()).unwrap();
        assert!(buffer.is_large_file());
        buffer.insert(0, "+");
        buffer.save(&recovery_dir).unwrap();
        assert_eq!(std::fs::read(&file_path).unwrap(), utf16("+hello\n"));
        buffer.saved_content()
    };

    assert_eq!(
        save_edited(1 << 20),
        Some(ContentDigest::of(&utf16("+hello\n")))
    );
    assert_eq!(save_edited(8), None);
}

/// A large file read whole, in an encoding read only so, keeps its text
/// after a save: it is not taken again as the bytes of the file it wrote,
/// which are that text encoded.
#[test]
fn a_large_file_read_whole_keeps_its_text_after_a_save() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let recovery_dir = temp_dir.path().join("recovery");
    let file_path = temp_dir.path().join("notes.txt");
    // UTF-16LE with a BOM: not UTF-8, so loaded whole and re-encoded on save.
    let mut bytes = vec![0xFF, 0xFE];
    bytes.extend("caf\u{e9}\n".encode_utf16().flat_map(u16::to_le_bytes));
    std::fs::write(&file_path, bytes).unwrap();
    let mut buffer = TextBuffer::load_large_file_confirmed(&file_path, 4, test_fs()).unwrap();
    assert!(buffer.is_large_file());

    buffer.insert(0, "+");
    buffer.save(&recovery_dir).unwrap();

    let len = buffer.len();
    assert_eq!(
        String::from_utf8(buffer.get_text_range_mut(0, len).unwrap()).unwrap(),
        "+caf\u{e9}\n"
    );
}

// ===== Line Ending Conversion Tests =====

mod line_ending_conversion {
    use super::*;

    #[test]
    fn test_convert_lf_to_crlf() {
        let input = b"Line 1\nLine 2\nLine 3\n";
        let result = super::format::convert_line_endings_to(input, LineEnding::CRLF);
        assert_eq!(result, b"Line 1\r\nLine 2\r\nLine 3\r\n");
    }

    #[test]
    fn test_convert_crlf_to_lf() {
        let input = b"Line 1\r\nLine 2\r\nLine 3\r\n";
        let result = super::format::convert_line_endings_to(input, LineEnding::LF);
        assert_eq!(result, b"Line 1\nLine 2\nLine 3\n");
    }

    #[test]
    fn test_convert_cr_to_lf() {
        let input = b"Line 1\rLine 2\rLine 3\r";
        let result = super::format::convert_line_endings_to(input, LineEnding::LF);
        assert_eq!(result, b"Line 1\nLine 2\nLine 3\n");
    }

    #[test]
    fn test_convert_mixed_to_crlf() {
        // Mixed line endings: LF, CRLF, CR
        let input = b"Line 1\nLine 2\r\nLine 3\r";
        let result = super::format::convert_line_endings_to(input, LineEnding::CRLF);
        assert_eq!(result, b"Line 1\r\nLine 2\r\nLine 3\r\n");
    }

    #[test]
    fn test_convert_lf_to_lf_is_noop() {
        let input = b"Line 1\nLine 2\nLine 3\n";
        let result = super::format::convert_line_endings_to(input, LineEnding::LF);
        assert_eq!(result, input.to_vec());
    }

    #[test]
    fn test_convert_empty_content() {
        let input = b"";
        let result = super::format::convert_line_endings_to(input, LineEnding::CRLF);
        assert_eq!(result, b"".to_vec());
    }

    #[test]
    fn test_convert_no_line_endings() {
        let input = b"No line endings here";
        let result = super::format::convert_line_endings_to(input, LineEnding::CRLF);
        assert_eq!(result, b"No line endings here".to_vec());
    }

    #[test]
    fn test_set_line_ending_marks_modified() {
        let mut buffer = TextBuffer::from_bytes(b"Hello\nWorld\n".to_vec(), test_fs());
        assert!(!buffer.is_modified());

        buffer.set_line_ending(LineEnding::CRLF);
        assert!(buffer.is_modified());
    }

    #[test]
    fn test_set_default_line_ending_does_not_mark_modified() {
        let mut buffer = TextBuffer::empty(test_fs());
        assert!(!buffer.is_modified());

        buffer.set_default_line_ending(LineEnding::CRLF);
        assert!(!buffer.is_modified());
        assert_eq!(buffer.line_ending(), LineEnding::CRLF);
    }

    #[test]
    fn test_save_to_file_converts_lf_to_crlf() {
        use tempfile::TempDir;

        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("test_lf_to_crlf.txt");

        // Create a file with LF line endings
        let original_content = b"Line 1\nLine 2\nLine 3\n";
        std::fs::write(&file_path, original_content).unwrap();

        // Load the file
        let mut buffer = TextBuffer::load_from_file(
            &file_path,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        )
        .unwrap();
        assert_eq!(buffer.line_ending(), LineEnding::LF);

        // Change line ending to CRLF
        buffer.set_line_ending(LineEnding::CRLF);
        assert_eq!(buffer.line_ending(), LineEnding::CRLF);
        assert!(buffer.is_modified());

        // Save the file
        buffer
            .save_to_file(&file_path, &temp_dir.path().join("recovery"))
            .unwrap();

        // Read back and verify CRLF
        let saved_bytes = std::fs::read(&file_path).unwrap();
        assert_eq!(&saved_bytes, b"Line 1\r\nLine 2\r\nLine 3\r\n");
    }

    #[test]
    fn test_save_to_file_converts_crlf_to_lf() {
        use tempfile::TempDir;

        let temp_dir = TempDir::new().unwrap();
        let file_path = temp_dir.path().join("test_crlf_to_lf.txt");

        // Create a file with CRLF line endings
        let original_content = b"Line 1\r\nLine 2\r\nLine 3\r\n";
        std::fs::write(&file_path, original_content).unwrap();

        // Load the file
        let mut buffer = TextBuffer::load_from_file(
            &file_path,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        )
        .unwrap();
        assert_eq!(buffer.line_ending(), LineEnding::CRLF);

        // Change line ending to LF
        buffer.set_line_ending(LineEnding::LF);
        assert_eq!(buffer.line_ending(), LineEnding::LF);
        assert!(buffer.is_modified());

        // Save the file
        buffer
            .save_to_file(&file_path, &temp_dir.path().join("recovery"))
            .unwrap();

        // Read back and verify LF (no CRLF)
        let saved_bytes = std::fs::read(&file_path).unwrap();
        assert_eq!(&saved_bytes, b"Line 1\nLine 2\nLine 3\n");
    }

    #[test]
    #[cfg(unix)]
    fn test_save_to_unwritable_file() -> anyhow::Result<()> {
        // Root (uid 0) bypasses Unix file permission checks, so these
        // permission-denied tests are meaningless when running as root.
        if unsafe { libc::getuid() } == 0 {
            eprintln!("Skipping test: root bypasses file permission checks");
            return Ok(());
        }
        use std::fs::Permissions;
        use std::os::unix::fs::PermissionsExt;
        use tempfile::TempDir;

        let temp_dir = TempDir::new().unwrap();
        let unwritable_dir = temp_dir.path().join("unwritable_dir");
        std::fs::create_dir(&unwritable_dir)?;

        let file_path = unwritable_dir.join("unwritable.txt");
        std::fs::write(&file_path, "original content")?;

        // Make directory unwritable to prevent rename/temp file creation
        std::fs::set_permissions(&unwritable_dir, Permissions::from_mode(0o555))?;

        let mut buffer = TextBuffer::from_bytes(b"new content".to_vec(), test_fs());
        let result = buffer.save_to_file(&file_path, &temp_dir.path().join("recovery"));

        // Verify that it returns SudoSaveRequired
        match result {
            Err(e) => {
                if let Some(sudo_err) = e.downcast_ref::<SudoSaveRequired>() {
                    assert_eq!(sudo_err.dest_path, file_path);
                    let temp_path = sudo_err.temp_path().as_path().to_path_buf();
                    assert!(temp_path.exists());
                    // Dropping the error deletes its temp file
                    drop(e);
                    assert!(!temp_path.exists());
                } else {
                    panic!("Expected SudoSaveRequired error, got: {:?}", e);
                }
            }
            Ok(_) => panic!("Expected error, but save succeeded"),
        }

        Ok(())
    }

    #[test]
    #[cfg(unix)]
    fn test_save_to_unwritable_directory() -> anyhow::Result<()> {
        // Root (uid 0) bypasses Unix file permission checks, so these
        // permission-denied tests are meaningless when running as root.
        if unsafe { libc::getuid() } == 0 {
            eprintln!("Skipping test: root bypasses file permission checks");
            return Ok(());
        }
        use std::fs::Permissions;
        use std::os::unix::fs::PermissionsExt;
        use tempfile::TempDir;

        let temp_dir = TempDir::new().unwrap();
        let unwritable_dir = temp_dir.path().join("unwritable_dir");
        std::fs::create_dir(&unwritable_dir)?;

        let file_path = unwritable_dir.join("test.txt");

        // Make directory unwritable (no write allowed)
        std::fs::set_permissions(&unwritable_dir, Permissions::from_mode(0o555))?;

        let mut buffer = TextBuffer::from_bytes(b"content".to_vec(), test_fs());
        let result = buffer.save_to_file(&file_path, &temp_dir.path().join("recovery"));

        match result {
            Err(e) => {
                if let Some(sudo_err) = e.downcast_ref::<SudoSaveRequired>() {
                    assert_eq!(sudo_err.dest_path, file_path);
                    assert!(sudo_err.temp_path().as_path().exists());
                    // A new file has no mode or owner to restore (#3641)
                    assert_eq!(sudo_err.mode, None);
                    assert_eq!(sudo_err.owner, None);
                    // It should be in /tmp because the directory was not writable
                    assert!(sudo_err
                        .temp_path()
                        .as_path()
                        .starts_with(std::env::temp_dir()));
                } else {
                    panic!("Expected SudoSaveRequired error, got: {:?}", e);
                }
            }
            Ok(_) => panic!("Expected error, but save succeeded"),
        }

        Ok(())
    }
}

mod large_file_encoding_tests {
    use super::*;

    #[test]
    fn test_large_file_encoding_confirmation_display() {
        let confirmation = LargeFileEncodingConfirmation {
            path: PathBuf::from("/test/file.txt"),
            file_size: 150 * 1024 * 1024, // 150 MB
            encoding: Encoding::ShiftJis,
        };

        let display = format!("{}", confirmation);
        assert!(display.contains("150 MB"), "Display: {}", display);
        assert!(display.contains("Shift-JIS"), "Display: {}", display);
        assert!(
            display.contains("requires full load"),
            "Display: {}",
            display
        );
    }

    #[test]
    fn test_large_file_encoding_confirmation_equality() {
        let a = LargeFileEncodingConfirmation {
            path: PathBuf::from("/test/file.txt"),
            file_size: 100 * 1024 * 1024,
            encoding: Encoding::Gb18030,
        };
        let b = LargeFileEncodingConfirmation {
            path: PathBuf::from("/test/file.txt"),
            file_size: 100 * 1024 * 1024,
            encoding: Encoding::Gb18030,
        };
        let c = LargeFileEncodingConfirmation {
            path: PathBuf::from("/test/other.txt"),
            file_size: 100 * 1024 * 1024,
            encoding: Encoding::Gb18030,
        };

        assert_eq!(a, b);
        assert_ne!(a, c);
    }

    #[test]
    fn test_encoding_requires_confirmation() {
        // Resynchronizable encodings should NOT require confirmation
        assert!(!Encoding::Utf8.requires_full_file_load());
        assert!(!Encoding::Utf8Bom.requires_full_file_load());
        assert!(!Encoding::Ascii.requires_full_file_load());
        assert!(!Encoding::Latin1.requires_full_file_load());
        assert!(!Encoding::Windows1252.requires_full_file_load());
        assert!(!Encoding::Windows1250.requires_full_file_load());
        assert!(!Encoding::Windows1251.requires_full_file_load());
        assert!(!Encoding::Utf16Le.requires_full_file_load());
        assert!(!Encoding::Utf16Be.requires_full_file_load());

        // Non-resynchronizable CJK encodings SHOULD require confirmation
        assert!(Encoding::Gb18030.requires_full_file_load());
        assert!(Encoding::Gbk.requires_full_file_load());
        assert!(Encoding::ShiftJis.requires_full_file_load());
        assert!(Encoding::EucKr.requires_full_file_load());
    }

    #[test]
    fn test_large_file_encoding_error_downcast() {
        // Verify that LargeFileEncodingConfirmation can be used as an anyhow error
        let confirmation = LargeFileEncodingConfirmation {
            path: PathBuf::from("/test/file.txt"),
            file_size: 200 * 1024 * 1024,
            encoding: Encoding::EucKr,
        };

        let error: anyhow::Error = confirmation.clone().into();
        let downcast = error.downcast_ref::<LargeFileEncodingConfirmation>();
        assert!(downcast.is_some());
        assert_eq!(downcast.unwrap().encoding, Encoding::EucKr);
    }
}

mod rebuild_pristine_saved_root_tests {
    use super::*;
    use crate::model::piece_tree::BufferLocation;
    use proptest::prelude::*;
    use std::sync::Arc;

    /// Create a large-file-mode TextBuffer from raw bytes, simulating what
    /// `load_from_file` does for files above the large-file threshold.
    fn large_file_buffer(content: &[u8]) -> TextBuffer {
        let fs: Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> =
            Arc::new(crate::model::filesystem::StdFileSystem);
        let bytes = content.len();
        let buffer = crate::model::piece_tree::StringBuffer::new_loaded(0, content.to_vec(), false);
        let piece_tree = if bytes > 0 {
            crate::model::piece_tree::PieceTree::new(BufferLocation::Stored(0), 0, bytes, None)
        } else {
            crate::model::piece_tree::PieceTree::empty()
        };
        let saved_root = piece_tree.root();
        TextBuffer {
            piece_tree,
            buffers: vec![buffer],
            next_buffer_id: 1,
            persistence: Persistence::new(fs, None, saved_root, Some(bytes)),
            file_kind: BufferFileKind::new(true, false),
            format: BufferFormat::new(LineEnding::LF, Encoding::Utf8),
            version: 0,
            journal: None,
            config: BufferConfig::default(),
        }
    }

    /// Simulate prepare_line_scan + scanning: pre-split and compute lf counts.
    fn scan_line_feeds(buf: &mut TextBuffer) -> Vec<(usize, usize)> {
        buf.piece_tree.split_leaves_to_chunk_size(LOAD_CHUNK_SIZE);
        let leaves = buf.piece_tree.get_leaves();
        let mut updates = Vec::new();
        for (idx, leaf) in leaves.iter().enumerate() {
            if leaf.line_feed_cnt.is_some() {
                continue;
            }
            let count = buf.scan_leaf(leaf).unwrap();
            updates.push((idx, count));
        }
        updates
    }

    /// Generate a repeating pattern with newlines for testing.
    fn make_content(size: usize) -> Vec<u8> {
        let line = b"abcdefghij0123456789ABCDEFGHIJ0123456789abcdefghij0123456789ABCDEFGHIJ\n";
        let mut out = Vec::with_capacity(size);
        while out.len() < size {
            let remaining = size - out.len();
            let take = remaining.min(line.len());
            out.extend_from_slice(&line[..take]);
        }
        out
    }

    #[test]
    fn test_no_edits_arc_ptr_eq() {
        let content = make_content(2 * 1024 * 1024);
        let expected_lf = content.iter().filter(|&&b| b == b'\n').count();
        let mut buf = large_file_buffer(&content);

        // Before scan, line_count should be None (large file, no indexing).
        assert!(buf.line_count().is_none());

        let updates = scan_line_feeds(&mut buf);
        buf.rebuild_with_pristine_saved_root(&updates);

        // After rebuild, line_count must be Some (exact).
        assert_eq!(buf.line_count(), Some(expected_lf + 1));

        // After rebuild with no edits, roots should be identical (Arc::ptr_eq).
        assert!(Arc::ptr_eq(
            buf.persistence.saved_root(),
            &buf.piece_tree.root()
        ));
        let diff = buf.diff_since_saved();
        assert!(diff.equal);
        assert!(buf.file_kind.has_line_feed_scan());
        assert_eq!(buf.get_all_text().unwrap(), content);
    }

    #[test]
    fn test_single_insertion() {
        let content = make_content(2 * 1024 * 1024);
        let mut buf = large_file_buffer(&content);
        let updates = scan_line_feeds(&mut buf);

        // Insert some text in the middle.
        let insert_offset = 1_000_000;
        let insert_text = b"INSERTED_TEXT\n";
        buf.insert_bytes(insert_offset, insert_text.to_vec());

        buf.rebuild_with_pristine_saved_root(&updates);

        // Content should match the shadow model.
        let mut expected = content.clone();
        expected.splice(insert_offset..insert_offset, insert_text.iter().copied());
        assert_eq!(buf.get_all_text().unwrap(), expected);

        // line_count must be Some (exact) after rebuild, even with edits.
        let expected_lf = expected.iter().filter(|&&b| b == b'\n').count();
        assert_eq!(buf.line_count(), Some(expected_lf + 1));

        // Diff should NOT be equal.
        let diff = buf.diff_since_saved();
        assert!(!diff.equal);
        assert!(!diff.byte_ranges.is_empty());
    }

    /// After rebuild + insert near EOF, diff byte_ranges must be
    /// document-absolute.  The bug: `with_doc_offsets` assigned consecutive
    /// offsets from 0 to the collected leaves, missing skipped (shared)
    /// subtrees' bytes.
    #[test]
    fn test_diff_byte_ranges_are_document_absolute_after_eof_insert() {
        let content = make_content(4 * 1024 * 1024); // 4MB → 4 chunks at 1MB each
        let mut buf = large_file_buffer(&content);
        let updates = scan_line_feeds(&mut buf);
        buf.rebuild_with_pristine_saved_root(&updates);

        // Insert 5 bytes near EOF (last 100 bytes of the file).
        let insert_offset = content.len() - 100;
        buf.insert_bytes(insert_offset, b"HELLO".to_vec());

        let diff = buf.diff_since_saved();
        assert!(!diff.equal, "diff should detect the insertion");
        assert!(
            !diff.byte_ranges.is_empty(),
            "byte_ranges should not be empty"
        );

        // byte_ranges must be near the end of the document, not near 0.
        let first_range = &diff.byte_ranges[0];
        assert!(
            first_range.start >= content.len() - 200,
            "byte_ranges should be document-absolute (near EOF): got {:?}, expected near {}",
            first_range,
            insert_offset,
        );
    }

    #[test]
    fn test_single_deletion() {
        let content = make_content(2 * 1024 * 1024);
        let mut buf = large_file_buffer(&content);
        let updates = scan_line_feeds(&mut buf);

        // Delete a range.
        let del_start = 500_000;
        let del_len = 1000;
        buf.delete_bytes(del_start, del_len);

        buf.rebuild_with_pristine_saved_root(&updates);

        let mut expected = content.clone();
        expected.drain(del_start..del_start + del_len);
        assert_eq!(buf.get_all_text().unwrap(), expected);

        let diff = buf.diff_since_saved();
        assert!(!diff.equal);
    }

    #[test]
    fn test_insert_and_delete() {
        let content = make_content(2 * 1024 * 1024);
        let mut buf = large_file_buffer(&content);
        let updates = scan_line_feeds(&mut buf);

        // Delete near the start, insert near the end.
        let del_start = 100_000;
        let del_len = 500;
        buf.delete_bytes(del_start, del_len);

        let insert_offset = 1_500_000; // in the post-delete document
        let insert_text = b"NEW_CONTENT\n";
        buf.insert_bytes(insert_offset, insert_text.to_vec());

        buf.rebuild_with_pristine_saved_root(&updates);

        // Build expected content.
        let mut expected = content.clone();
        expected.drain(del_start..del_start + del_len);
        expected.splice(insert_offset..insert_offset, insert_text.iter().copied());
        assert_eq!(buf.get_all_text().unwrap(), expected);

        let diff = buf.diff_since_saved();
        assert!(!diff.equal);
    }

    #[test]
    fn test_multiple_scattered_edits() {
        let content = make_content(3 * 1024 * 1024);
        let mut buf = large_file_buffer(&content);
        let updates = scan_line_feeds(&mut buf);
        let mut expected = content.clone();

        // Apply several edits across chunk boundaries, tracking the shadow model.
        // Edit 1: delete at offset 100k
        buf.delete_bytes(100_000, 200);
        expected.drain(100_000..100_200);

        // Edit 2: insert at offset 500k (in current doc, which shifted)
        buf.insert_bytes(500_000, b"AAAA\n".to_vec());
        expected.splice(500_000..500_000, b"AAAA\n".iter().copied());

        // Edit 3: delete at offset 2M
        buf.delete_bytes(2_000_000, 300);
        expected.drain(2_000_000..2_000_300);

        // Edit 4: insert at offset 1M
        buf.insert_bytes(1_000_000, b"BBBB\n".to_vec());
        expected.splice(1_000_000..1_000_000, b"BBBB\n".iter().copied());

        buf.rebuild_with_pristine_saved_root(&updates);

        assert_eq!(buf.get_all_text().unwrap(), expected);
        let diff = buf.diff_since_saved();
        assert!(!diff.equal);
    }

    #[test]
    fn test_content_preserved_after_rebuild() {
        // Verify that get_all_text matches before and after rebuild for
        // a buffer with edits.
        let content = make_content(2 * 1024 * 1024);
        let mut buf = large_file_buffer(&content);
        let updates = scan_line_feeds(&mut buf);

        buf.insert_bytes(0, b"HEADER\n".to_vec());
        buf.delete_bytes(1_000_000, 500);

        let text_before = buf.get_all_text().unwrap();
        buf.rebuild_with_pristine_saved_root(&updates);
        let text_after = buf.get_all_text().unwrap();

        assert_eq!(text_before, text_after);
    }

    /// Create a large-file-mode TextBuffer backed by an actual file on disk
    /// (Unloaded buffer), matching the real `load_from_file` code path.
    pub(super) fn large_file_buffer_unloaded(
        path: &std::path::Path,
        file_size: usize,
    ) -> TextBuffer {
        let fs: Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> =
            Arc::new(crate::model::filesystem::StdFileSystem);
        let buffer = crate::model::piece_tree::StringBuffer::new_unloaded(
            0,
            path.to_path_buf(),
            0,
            file_size,
        );
        let piece_tree = if file_size > 0 {
            crate::model::piece_tree::PieceTree::new(BufferLocation::Stored(0), 0, file_size, None)
        } else {
            crate::model::piece_tree::PieceTree::empty()
        };
        let saved_root = piece_tree.root();
        TextBuffer {
            piece_tree,
            buffers: vec![buffer],
            next_buffer_id: 1,
            persistence: Persistence::new(
                fs,
                Some(path.to_path_buf()),
                saved_root,
                Some(file_size),
            ),
            file_kind: BufferFileKind::new(true, false),
            format: BufferFormat::new(LineEnding::LF, Encoding::Utf8),
            version: 0,
            journal: None,
            config: BufferConfig::default(),
        }
    }

    /// `next_line_start_within` answers where the next line begins without
    /// reading the line — the property every scroll and row-counting caller
    /// needs on a file whose "line" is the whole file.
    #[test]
    fn next_line_start_reads_only_what_it_scans() {
        let mut buf = TextBuffer::from_str_test("one\ntwo\nthree");

        assert_eq!(buf.next_line_start_within(0, 64), Some(4));
        assert_eq!(buf.next_line_start_within(4, 64), Some(8));
        // Scanning from inside a line finds that line's own break.
        assert_eq!(buf.next_line_start_within(5, 64), Some(8));
        // The last line has no terminator.
        assert_eq!(buf.next_line_start_within(8, 64), None);
        // Past the end.
        assert_eq!(buf.next_line_start_within(99, 64), None);
    }

    /// The cap is the whole point: a search that runs past it reports "no line
    /// break in reach" rather than walking the file.
    #[test]
    fn next_line_start_stops_at_the_cap() {
        let mut content = "x".repeat(10_000);
        content.push('\n');
        content.push_str("after");
        let mut buf = TextBuffer::from_str_test(&content);

        assert_eq!(buf.next_line_start_within(0, 100), None);
        assert_eq!(buf.next_line_start_within(0, 20_000), Some(10_001));

        // And it costs what it scans, not what the line contains.
        crate::counters::work::reset();
        assert_eq!(buf.next_line_start_within(0, 100), None);
        let read = crate::counters::work::buffer_bytes_read();
        assert!(
            read <= 100,
            "a 100-byte capped scan read {read} bytes of a {} byte line",
            content.len()
        );
    }

    /// On the lazily-loaded path the scan pulls chunks as it reaches them and
    /// no further — the same laziness a read has, without the copy.
    #[test]
    fn next_line_start_on_an_unloaded_buffer_loads_only_what_it_reaches() {
        // 4 MB with a newline early on, so the answer is a long way from the
        // end of the file.
        let mut content = vec![b'x'; 4 * 1024 * 1024];
        content[1000] = b'\n';
        let tmp = tempfile::NamedTempFile::new().unwrap();
        std::fs::write(tmp.path(), &content).unwrap();
        let mut buf = large_file_buffer_unloaded(tmp.path(), content.len());

        assert_eq!(buf.next_line_start_within(0, 64 * 1024), Some(1001));
        assert!(
            buf.resident_bytes() < content.len(),
            "the scan pulled the whole file in ({} of {} bytes resident)",
            buf.resident_bytes(),
            content.len()
        );

        // No newline within the cap further in: still bounded.
        assert_eq!(buf.next_line_start_within(2_000_000, 4096), None);
    }

    /// The backward twin: the start of the line containing a byte, bounded.
    #[test]
    fn prev_line_start_is_bounded_and_exact_within_the_bound() {
        let mut buf = TextBuffer::from_str_test("one\ntwo\nthree");

        assert_eq!(buf.prev_line_start_within(0, 64), Some(0));
        assert_eq!(buf.prev_line_start_within(2, 64), Some(0));
        assert_eq!(buf.prev_line_start_within(4, 64), Some(4));
        assert_eq!(buf.prev_line_start_within(6, 64), Some(4));
        assert_eq!(buf.prev_line_start_within(10, 64), Some(8));

        // Out of reach: a line whose start is further back than the cap.
        let long = "x".repeat(10_000);
        let mut buf = TextBuffer::from_str_test(&long);
        assert_eq!(buf.prev_line_start_within(9_000, 100), None);
        assert_eq!(buf.prev_line_start_within(9_000, 20_000), Some(0));
    }

    /// A stretch known to hold no line break is not walked to find that out —
    /// the question every layout pass asks about a file with no line structure
    /// — and editing inside it does not make the editor forget.
    ///
    /// A buffer built from memory has its per-piece line-feed counts from the
    /// start, so here the search never has to read anything at all; on a
    /// lazily-loaded file it reads each piece once and then behaves like this.
    /// Either way the answer comes from the piece tree, and the tree carries it
    /// across edits.
    #[test]
    fn a_newline_free_stretch_survives_edits_that_cannot_add_a_break() {
        let content = "x".repeat(200_000);
        let mut buf = TextBuffer::from_str_test(&content);

        crate::counters::work::reset();
        assert_eq!(buf.next_line_start_within(0, 100_000), None);
        assert_eq!(
            crate::counters::work::buffer_bytes_read(),
            0,
            "the tree already counts the line feeds in this piece; the search \
             must not re-derive that by reading it"
        );

        // Typing a character cannot introduce a line break, so the answer is
        // still known — this is the keystroke case, where re-walking would cost
        // a quarter of a megabyte per press.
        buf.insert(10, "y");
        crate::counters::work::reset();
        assert_eq!(buf.next_line_start_within(0, 100_000), None);
        assert_eq!(
            crate::counters::work::buffer_bytes_read(),
            0,
            "an insertion with no newline in it must not cost a rescan"
        );

        // Deleting cannot introduce one either.
        buf.delete(10..11);
        crate::counters::work::reset();
        assert_eq!(buf.next_line_start_within(0, 100_000), None);
        assert_eq!(crate::counters::work::buffer_bytes_read(), 0);

        // But an inserted newline is noticed, which is the whole correctness
        // requirement.
        buf.insert(50, "\n");
        assert_eq!(buf.next_line_start_within(0, 100_000), Some(51));
    }

    #[test]
    fn test_unloaded_buffer_no_edits_line_count() {
        let content = make_content(2 * 1024 * 1024);
        let expected_lf = content.iter().filter(|&&b| b == b'\n').count();

        let tmp = tempfile::NamedTempFile::new().unwrap();
        std::fs::write(tmp.path(), &content).unwrap();
        let mut buf = large_file_buffer_unloaded(tmp.path(), content.len());

        assert!(
            buf.line_count().is_none(),
            "before scan, line_count should be None"
        );

        let updates = scan_line_feeds(&mut buf);
        buf.rebuild_with_pristine_saved_root(&updates);

        assert_eq!(
            buf.line_count(),
            Some(expected_lf + 1),
            "after rebuild, line_count must be exact"
        );
        assert!(buf.file_kind.has_line_feed_scan());
    }

    #[test]
    fn test_unloaded_buffer_with_edits_line_count() {
        let content = make_content(2 * 1024 * 1024);

        let tmp = tempfile::NamedTempFile::new().unwrap();
        std::fs::write(tmp.path(), &content).unwrap();
        let mut buf = large_file_buffer_unloaded(tmp.path(), content.len());

        let updates = scan_line_feeds(&mut buf);

        // Insert text in the middle (creates an Added piece).
        let insert_text = b"INSERTED\n";
        buf.insert_bytes(1_000_000, insert_text.to_vec());

        buf.rebuild_with_pristine_saved_root(&updates);

        let mut expected = content.clone();
        expected.splice(1_000_000..1_000_000, insert_text.iter().copied());
        let expected_lf = expected.iter().filter(|&&b| b == b'\n').count();

        assert_eq!(
            buf.line_count(),
            Some(expected_lf + 1),
            "after rebuild with edits, line_count must be exact"
        );
        assert!(buf.file_kind.has_line_feed_scan());
    }

    /// Regression test for #2596: when a viewport chunk is loaded (via
    /// `get_text_range_mut`) BEFORE the line-index scan, that load carves the
    /// chunk on a `CHUNK_ALIGNMENT` (64 KB) boundary, restructuring the tree.
    /// `prepare_line_scan` then splits the surviving Stored regions on the
    /// `LOAD_CHUNK_SIZE` (1 MB) grid, so the scanned leaf boundaries no longer
    /// match a freshly re-split *uniform* pristine tree. Applying the
    /// index-keyed scan updates to that pristine tree landed line-feed counts
    /// on the wrong leaves, dropping the counts of the leaves past the first
    /// misaligned boundary — the buffer reported fewer lines than it has, so
    /// Go to Line clamped below the real last line.
    #[test]
    fn test_line_count_correct_when_chunk_loaded_before_scan() {
        let content = make_content(2 * 1024 * 1024); // 2 MB → 2 pristine chunks
        let expected_lf = content.iter().filter(|&&b| b == b'\n').count();

        let tmp = tempfile::NamedTempFile::new().unwrap();
        std::fs::write(tmp.path(), &content).unwrap();
        let mut buf = large_file_buffer_unloaded(tmp.path(), content.len());

        // Simulate the viewport rendering a region past the first 1 MB before
        // the scan runs. The load starts at a 64 KB-aligned offset that is not
        // a 1 MB multiple, so it splits the tree off the uniform grid.
        let _ = buf.get_text_range_mut(1_500_000, 4096).unwrap();
        assert!(
            buf.piece_tree.get_leaves().len() > 1,
            "viewport load should have restructured the tree"
        );

        let updates = scan_line_feeds(&mut buf);
        buf.rebuild_with_pristine_saved_root(&updates);

        assert_eq!(
            buf.line_count(),
            Some(expected_lf + 1),
            "line_count must be exact even when a chunk was loaded before the scan"
        );
        assert!(buf.file_kind.has_line_feed_scan());
        // Diff must see no edits (scanning is not an edit).
        assert!(buf.diff_since_saved().equal);
        // Content must round-trip unchanged (read lazily — the file stays
        // unloaded after a scan).
        let total = buf.total_bytes();
        assert_eq!(buf.get_text_range_mut(0, total).unwrap(), content);
        // ...and the line count is still exact once fully loaded.
        assert_eq!(buf.line_count(), Some(expected_lf + 1));
    }

    /// Fill `size` bytes with fixed-width lines (`line_len - 1` `x`s + `\n`),
    /// truncating the final line. Varying `line_len` moves the newlines around
    /// relative to the 64 KB / 1 MB chunk boundaries.
    fn make_lines(size: usize, line_len: usize) -> Vec<u8> {
        let line_len = line_len.max(1);
        let mut out = Vec::with_capacity(size);
        while out.len() < size {
            let remaining = size - out.len();
            if remaining >= line_len {
                out.extend(std::iter::repeat_n(b'x', line_len - 1));
                out.push(b'\n');
            } else {
                out.extend(std::iter::repeat_n(b'x', remaining));
            }
        }
        out
    }

    proptest! {
        // Each case does MB-scale disk I/O (write + lazy reads + a full scan),
        // so keep the case count modest.
        #![proptest_config(ProptestConfig::with_cases(48))]

        /// The invariant behind #2596: after the line-index scan the reported
        /// line count must be exact **no matter which chunks were loaded** (i.e.
        /// however the piece tree was split) before the scan ran. Viewport loads
        /// land on the 64 KB `CHUNK_ALIGNMENT` grid, while the scan and the
        /// pristine rebuild reason in 1 MB `LOAD_CHUNK_SIZE` units, so any
        /// pre-scan load can leave the tree split off that grid. The bug applied
        /// the index-keyed scan counts to a uniformly re-split pristine tree,
        /// which undercounted whenever the boundaries diverged.
        #[test]
        fn prop_line_count_exact_after_scan_with_arbitrary_preloads(
            // > 1 MB so the file spans several chunks (and crosses boundaries).
            extra_bytes in 0usize..(2 * 1024 * 1024),
            line_len in 20usize..200,
            // Up to four arbitrary viewport loads before the scan: an offset
            // (as a fraction of the file) and a length.
            loads in prop::collection::vec((0u8..=255u8, 1usize..(1024 * 1024)), 0..5),
        ) {
            let size = 1024 * 1024 + extra_bytes;
            let content = make_lines(size, line_len);
            let expected_lf = content.iter().filter(|&&b| b == b'\n').count();

            let tmp = tempfile::NamedTempFile::new().unwrap();
            std::fs::write(tmp.path(), &content).unwrap();
            let mut buf = large_file_buffer_unloaded(tmp.path(), content.len());

            // Load arbitrary viewport chunks BEFORE scanning, restructuring the
            // tree off the 1 MB grid in unpredictable ways.
            for (off_pct, len) in loads {
                let total = buf.total_bytes();
                let offset = (total - 1) * off_pct as usize / 255;
                let len = len.min(total - offset).max(1);
                let _ = buf.get_text_range_mut(offset, len).unwrap();
            }

            let updates = scan_line_feeds(&mut buf);
            buf.rebuild_with_pristine_saved_root(&updates);

            prop_assert_eq!(buf.line_count(), Some(expected_lf + 1));
            // Scanning is not an edit.
            prop_assert!(buf.diff_since_saved().equal);
            // Content round-trips unchanged.
            let total = buf.total_bytes();
            prop_assert_eq!(buf.get_text_range_mut(0, total).unwrap(), content);
        }
    }

    /// After rebuild, diff_since_saved should visit a small number of nodes
    /// proportional to edit regions, NOT the full tree. This catches
    /// regressions where Arc pointers are accidentally destroyed (e.g. by
    /// flattening and rebuilding the tree).
    #[test]
    fn test_diff_efficiency_after_rebuild() {
        // Use 32MB so the tree has ~32 leaves (at 1MB chunk size),
        // making the efficiency difference between O(log N) and O(N) clear.
        let content = make_content(32 * 1024 * 1024);
        let mut buf = large_file_buffer(&content);

        let updates = scan_line_feeds(&mut buf);

        // Insert a small piece of text in one chunk.
        buf.insert_bytes(1_000_000, b"HELLO".to_vec());

        buf.rebuild_with_pristine_saved_root(&updates);

        let diff = buf.diff_since_saved();
        assert!(!diff.equal);

        let total_leaves = buf.piece_tree.get_leaves().len();
        // The diff should visit far fewer nodes than the total tree.
        // With path-copying, only the path from root to the edited leaf
        // (and its immediate neighbours) should be visited — roughly
        // O(log N) nodes, not O(N).
        assert!(
            diff.nodes_visited < total_leaves,
            "diff visited {} nodes but tree has {} leaves — \
                 Arc::ptr_eq short-circuiting is not working",
            diff.nodes_visited,
            total_leaves,
        );
    }

    /// After rebuild_with_pristine_saved_root, loading a small viewport
    /// range must NOT cause the entire original file buffer to be loaded.
    /// This is a regression test for a bug where the pristine tree's 1MB
    /// pieces all referenced Stored(0) (the whole-file buffer). Because
    /// piece_view.bytes (1MB) <= LOAD_CHUNK_SIZE, get_text_range_mut took
    /// the "load_small_buffer" path, calling load() on the 814MB buffer.
    #[test]
    fn test_viewport_load_after_rebuild_does_not_load_entire_file() {
        use std::sync::atomic::{AtomicUsize, Ordering};

        /// Filesystem wrapper that tracks the largest read_range call.
        struct TrackingFs {
            inner: crate::model::filesystem::StdFileSystem,
            max_read_range_len: Arc<AtomicUsize>,
        }

        impl crate::model::filesystem::FileSystem for TrackingFs {
            fn style(&self) -> crate::model::host_path::PathStyle {
                self.inner.style()
            }

            fn read_file(&self, path: &HostPath) -> std::io::Result<Vec<u8>> {
                let path = path.as_path();
                self.inner.read_file(path.as_host())
            }
            fn read_range(
                &self,
                path: &HostPath,
                offset: u64,
                len: usize,
            ) -> std::io::Result<Vec<u8>> {
                let path = path.as_path();
                self.max_read_range_len.fetch_max(len, Ordering::SeqCst);
                self.inner.read_range(path.as_host(), offset, len)
            }
            fn write_file(&self, path: &HostPath, data: &[u8]) -> std::io::Result<()> {
                let path = path.as_path();
                self.inner.write_file(path.as_host(), data)
            }
            fn create_file(
                &self,
                path: &HostPath,
            ) -> std::io::Result<Box<dyn crate::model::filesystem::FileWriter>> {
                let path = path.as_path();
                self.inner.create_file(path.as_host())
            }
            fn create_new_file(
                &self,
                path: &HostPath,
            ) -> std::io::Result<Box<dyn crate::model::filesystem::FileWriter>> {
                let path = path.as_path();
                self.inner.create_new_file(path.as_host())
            }
            fn create_new_private_file(
                &self,
                path: &HostPath,
            ) -> std::io::Result<Box<dyn crate::model::filesystem::FileWriter>> {
                let path = path.as_path();
                self.inner.create_new_private_file(path.as_host())
            }
            fn open_file(
                &self,
                path: &HostPath,
            ) -> std::io::Result<Box<dyn crate::model::filesystem::FileReader>> {
                let path = path.as_path();
                self.inner.open_file(path.as_host())
            }
            fn open_file_for_write(
                &self,
                path: &HostPath,
            ) -> std::io::Result<Box<dyn crate::model::filesystem::FileWriter>> {
                let path = path.as_path();
                self.inner.open_file_for_write(path.as_host())
            }
            fn open_file_for_append(
                &self,
                path: &HostPath,
            ) -> std::io::Result<Box<dyn crate::model::filesystem::FileWriter>> {
                let path = path.as_path();
                self.inner.open_file_for_append(path.as_host())
            }
            fn set_file_length(&self, path: &HostPath, len: u64) -> std::io::Result<()> {
                let path = path.as_path();
                self.inner.set_file_length(path.as_host(), len)
            }
            fn rename(&self, from: &HostPath, to: &HostPath) -> std::io::Result<()> {
                let from = from.as_path();
                let to = to.as_path();
                self.inner.rename(from.as_host(), to.as_host())
            }
            fn copy(&self, from: &HostPath, to: &HostPath) -> std::io::Result<u64> {
                let from = from.as_path();
                let to = to.as_path();
                self.inner.copy(from.as_host(), to.as_host())
            }
            fn remove_file(&self, path: &HostPath) -> std::io::Result<()> {
                let path = path.as_path();
                self.inner.remove_file(path.as_host())
            }
            fn remove_dir(&self, path: &HostPath) -> std::io::Result<()> {
                let path = path.as_path();
                self.inner.remove_dir(path.as_host())
            }
            fn metadata(
                &self,
                path: &HostPath,
            ) -> std::io::Result<crate::model::filesystem::FileMetadata> {
                let path = path.as_path();
                self.inner.metadata(path.as_host())
            }
            fn symlink_metadata(
                &self,
                path: &HostPath,
            ) -> std::io::Result<crate::model::filesystem::FileMetadata> {
                let path = path.as_path();
                self.inner.symlink_metadata(path.as_host())
            }
            fn is_dir(&self, path: &HostPath) -> std::io::Result<bool> {
                let path = path.as_path();
                self.inner.is_dir(path.as_host())
            }
            fn is_file(&self, path: &HostPath) -> std::io::Result<bool> {
                let path = path.as_path();
                self.inner.is_file(path.as_host())
            }
            fn set_permissions(
                &self,
                path: &HostPath,
                permissions: &crate::model::filesystem::FilePermissions,
            ) -> std::io::Result<()> {
                let path = path.as_path();
                self.inner.set_permissions(path.as_host(), permissions)
            }
            fn is_owner(&self, path: &HostPath) -> bool {
                let path = path.as_path();
                self.inner.is_owner(path.as_host())
            }
            fn read_dir(
                &self,
                path: &HostPath,
            ) -> std::io::Result<Vec<crate::model::filesystem::DirEntry>> {
                let path = path.as_path();
                self.inner.read_dir(path.as_host())
            }
            fn create_dir(&self, path: &HostPath) -> std::io::Result<()> {
                let path = path.as_path();
                self.inner.create_dir(path.as_host())
            }
            fn create_dir_all(&self, path: &HostPath) -> std::io::Result<()> {
                let path = path.as_path();
                self.inner.create_dir_all(path.as_host())
            }
            fn canonicalize(&self, path: &HostPath) -> std::io::Result<HostPathBuf> {
                let path = path.as_path();
                self.inner.canonicalize(path.as_host())
            }
            fn current_uid(&self) -> u32 {
                self.inner.current_uid()
            }
            fn sudo_write(
                &self,
                path: &HostPath,
                data: &[u8],
                mode: Option<u32>,
                owner: Option<(u32, u32)>,
            ) -> std::io::Result<()> {
                let path = path.as_path();
                self.inner.sudo_write(path.as_host(), data, mode, owner)
            }
            fn search_file(
                &self,
                path: &HostPath,
                pattern: &str,
                opts: &crate::model::filesystem::FileSearchOptions,
            ) -> std::io::Result<Vec<SearchMatch>> {
                crate::model::filesystem::default_search_file(&self.inner, path, pattern, opts)
            }
            fn walk(
                &self,
                root: &HostPath,
                opts: &crate::model::filesystem::WalkOptions<'_>,
                cancel: &std::sync::atomic::AtomicBool,
                on_entry: &mut dyn FnMut(crate::model::filesystem::WalkEntry<'_>) -> bool,
            ) -> std::io::Result<()> {
                let root = root.as_path();
                self.inner.walk(root.as_host(), opts, cancel, on_entry)
            }
        }

        // Create a 3MB file with newlines (3 chunks at LOAD_CHUNK_SIZE=1MB).
        let file_size = LOAD_CHUNK_SIZE * 3;
        let content = make_content(file_size);

        let tmp = tempfile::NamedTempFile::new().unwrap();
        std::fs::write(tmp.path(), &content).unwrap();

        let max_read = Arc::new(AtomicUsize::new(0));
        let fs: Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> =
            Arc::new(TrackingFs {
                inner: crate::model::filesystem::StdFileSystem,
                max_read_range_len: max_read.clone(),
            });

        // Build an unloaded large-file buffer with the tracking FS.
        let buffer = crate::model::piece_tree::StringBuffer::new_unloaded(
            0,
            tmp.path().to_path_buf(),
            0,
            file_size,
        );
        let piece_tree = PieceTree::new(BufferLocation::Stored(0), 0, file_size, None);
        let saved_root = piece_tree.root();
        let mut buf = TextBuffer {
            piece_tree,
            buffers: vec![buffer],
            next_buffer_id: 1,
            persistence: Persistence::new(
                fs,
                Some(tmp.path().to_path_buf()),
                saved_root,
                Some(file_size),
            ),
            file_kind: BufferFileKind::new(true, false),
            format: BufferFormat::new(LineEnding::LF, Encoding::Utf8),
            version: 0,
            journal: None,
            config: BufferConfig::default(),
        };

        // Load a small viewport in the middle (forces chunk splitting).
        let viewport_offset = LOAD_CHUNK_SIZE + 100; // somewhere in chunk 2
        buf.get_text_range_mut(viewport_offset, 4096).unwrap();

        // Run the line-feed scan and rebuild the pristine tree.
        let updates = scan_line_feeds(&mut buf);
        buf.rebuild_with_pristine_saved_root(&updates);

        // Reset the tracker — we only care about reads AFTER the rebuild.
        max_read.store(0, Ordering::SeqCst);

        // Load the same viewport range again.
        buf.get_text_range_mut(viewport_offset, 4096).unwrap();

        let largest_read = max_read.load(Ordering::SeqCst);
        assert!(
            largest_read <= LOAD_CHUNK_SIZE,
            "After rebuild, loading a viewport triggered a read of {} bytes \
                 (file_size={}). This means the entire Stored buffer is being \
                 loaded instead of just the needed chunk.",
            largest_read,
            file_size,
        );
    }

    /// After rebuild_with_pristine_saved_root, loading a viewport must not
    /// destroy the line feed counts on pieces. The chunk-split path in
    /// get_text_range_mut calls split_at_offset, which invokes
    /// compute_line_feeds_static — returning None for unloaded buffers.
    /// This turns exact line numbers back into byte-based estimates.
    #[test]
    fn test_viewport_load_after_rebuild_preserves_line_counts() {
        let file_size = LOAD_CHUNK_SIZE * 3;
        let content = make_content(file_size);

        let tmp = tempfile::NamedTempFile::new().unwrap();
        std::fs::write(tmp.path(), &content).unwrap();
        let mut buf = large_file_buffer_unloaded(tmp.path(), content.len());

        // Scan + rebuild so every leaf has a known line_feed_cnt.
        let updates = scan_line_feeds(&mut buf);
        buf.rebuild_with_pristine_saved_root(&updates);

        let line_count_before = buf.piece_tree.line_count();
        assert!(
            line_count_before.is_some(),
            "line_count must be Some after rebuild"
        );

        // Load a viewport that starts in the MIDDLE of a piece, forcing
        // split_at_offset (not just replace_buffer_reference).
        let mid_piece_offset = LOAD_CHUNK_SIZE + LOAD_CHUNK_SIZE / 2;
        buf.get_text_range_mut(mid_piece_offset, 4096).unwrap();

        let line_count_after = buf.piece_tree.line_count();
        assert!(
            line_count_after.is_some(),
            "line_count must still be Some after viewport load \
                 (was {:?} before, now {:?})",
            line_count_before,
            line_count_after,
        );
        assert_eq!(
            line_count_before, line_count_after,
            "line_count must not change after viewport load"
        );
    }

    /// Same test but with Unloaded data (the fixup path).
    #[test]
    fn test_diff_efficiency_after_rebuild_unloaded() {
        let content = make_content(32 * 1024 * 1024);

        let tmp = tempfile::NamedTempFile::new().unwrap();
        std::fs::write(tmp.path(), &content).unwrap();
        let mut buf = large_file_buffer_unloaded(tmp.path(), content.len());

        let updates = scan_line_feeds(&mut buf);

        buf.insert_bytes(1_000_000, b"HELLO".to_vec());

        buf.rebuild_with_pristine_saved_root(&updates);

        let diff = buf.diff_since_saved();
        assert!(!diff.equal);

        let total_leaves = buf.piece_tree.get_leaves().len();
        assert!(
            diff.nodes_visited < total_leaves,
            "diff visited {} nodes but tree has {} leaves — \
                 Arc::ptr_eq short-circuiting is not working (unloaded path)",
            diff.nodes_visited,
            total_leaves,
        );
    }
}

/// Matches with their line, column and line text.
mod search_with_lines {
    use super::*;

    fn make_buffer(content: &[u8]) -> TextBuffer {
        TextBuffer::from_bytes(content.to_vec(), test_fs())
    }

    fn make_regex(pattern: &str) -> regex::bytes::Regex {
        regex::bytes::Regex::new(pattern).unwrap()
    }

    struct Scan {
        matches: Vec<SearchMatch>,
        capped: bool,
    }

    /// Up to `max_matches` matches with their lines, read in small windows so
    /// even short texts cross window boundaries.
    fn scan_all(buf: &mut TextBuffer, regex: regex::bytes::Regex, max_matches: usize) -> Scan {
        let mut search = RegexSearch::new(&q(&regex, 32), 0..buf.len(), buf)
            .with_lines(1)
            .with_window(100);
        let matches = search.run(buf, max_matches).unwrap();
        Scan {
            capped: !search.is_done(),
            matches,
        }
    }

    #[test]
    fn single_chunk_line_col_context() {
        let mut buf = make_buffer(b"hello world\nfoo bar\nbaz quux\n");
        let state = scan_all(&mut buf, make_regex("bar"), 100);
        assert_eq!(state.matches.len(), 1);
        let m = &state.matches[0];
        assert_eq!(m.line, 2);
        assert_eq!(m.column, 5); // "foo bar" → 'b' at column 5
        assert_eq!(m.context, "foo bar");
        assert_eq!(m.byte_offset, 16); // "hello world\nfoo " = 16 bytes
        assert_eq!(m.length, 3);
    }

    #[test]
    fn multiple_matches_correct_lines() {
        let mut buf = make_buffer(b"aaa\nbbb\nccc\naaa\n");
        let state = scan_all(&mut buf, make_regex("aaa"), 100);
        assert_eq!(state.matches.len(), 2);
        assert_eq!(state.matches[0].line, 1);
        assert_eq!(state.matches[0].context, "aaa");
        assert_eq!(state.matches[1].line, 4);
        assert_eq!(state.matches[1].context, "aaa");
    }

    #[test]
    fn match_on_last_line_no_trailing_newline() {
        let mut buf = make_buffer(b"line1\nline2\ntarget");
        let state = scan_all(&mut buf, make_regex("target"), 100);
        assert_eq!(state.matches.len(), 1);
        let m = &state.matches[0];
        assert_eq!(m.line, 3);
        assert_eq!(m.column, 1);
        assert_eq!(m.context, "target");
    }

    #[test]
    fn match_at_first_byte() {
        let mut buf = make_buffer(b"target\nother\n");
        let state = scan_all(&mut buf, make_regex("target"), 100);
        assert_eq!(state.matches.len(), 1);
        let m = &state.matches[0];
        assert_eq!(m.line, 1);
        assert_eq!(m.column, 1);
        assert_eq!(m.byte_offset, 0);
    }

    #[test]
    fn max_matches_caps() {
        let mut buf = make_buffer(b"a\na\na\na\na\n");
        let state = scan_all(&mut buf, make_regex("a"), 3);
        assert_eq!(state.matches.len(), 3);
        assert!(state.capped);
    }

    #[test]
    fn case_insensitive_regex() {
        let mut buf = make_buffer(b"Hello\nhello\nHELLO\n");
        let state = scan_all(&mut buf, make_regex("(?i)hello"), 100);
        assert_eq!(state.matches.len(), 3);
        assert_eq!(state.matches[0].line, 1);
        assert_eq!(state.matches[1].line, 2);
        assert_eq!(state.matches[2].line, 3);
    }

    #[test]
    fn whole_word_boundary() {
        let mut buf = make_buffer(b"foobar\nfoo bar\nfoo\n");
        let state = scan_all(&mut buf, make_regex(r"\bfoo\b"), 100);
        assert_eq!(state.matches.len(), 2);
        assert_eq!(state.matches[0].line, 2);
        assert_eq!(state.matches[0].column, 1);
        assert_eq!(state.matches[1].line, 3);
    }

    /// Force multi-chunk processing by creating a large file buffer
    /// with small piece-tree leaves, then verify line numbers are
    /// correct across chunk boundaries.
    #[test]
    fn multi_chunk_line_numbers_correct() {
        // Build content: 100 lines of "line_NNN\n"
        let mut content = Vec::new();
        for i in 1..=100 {
            content.extend_from_slice(format!("line_{:03}\n", i).as_bytes());
        }

        // Load as a "large file" with tiny threshold to force multiple
        // piece-tree leaves (chunks).
        let temp_dir = tempfile::TempDir::new().unwrap();
        let path = temp_dir.path().join("test.txt");
        std::fs::write(&path, &content).unwrap();
        let mut buffer = TextBuffer::load_from_file(&path, 10, test_fs()).unwrap();

        let state = scan_all(&mut buffer, make_regex("line_050"), 100);
        assert_eq!(state.matches.len(), 1);
        let m = &state.matches[0];
        assert_eq!(m.line, 50);
        assert_eq!(m.column, 1);
        assert_eq!(m.context, "line_050");
    }

    /// Verify that matches near chunk boundaries don't produce
    /// duplicate results (overlap deduplication).
    #[test]
    fn multi_chunk_no_duplicate_matches() {
        let mut content = Vec::new();
        for i in 1..=100 {
            content.extend_from_slice(format!("word_{:03}\n", i).as_bytes());
        }

        let temp_dir = tempfile::TempDir::new().unwrap();
        let path = temp_dir.path().join("test.txt");
        std::fs::write(&path, &content).unwrap();
        let mut buffer = TextBuffer::load_from_file(&path, 10, test_fs()).unwrap();

        // Search for a pattern that appears exactly once per line
        let state = scan_all(&mut buffer, make_regex("word_"), 200);
        assert_eq!(
            state.matches.len(),
            100,
            "Should find exactly 100 matches (one per line), no duplicates"
        );

        // Verify line numbers are sequential 1..=100
        for (i, m) in state.matches.iter().enumerate() {
            assert_eq!(
                m.line,
                i + 1,
                "Match {} should be on line {}, got {}",
                i,
                i + 1,
                m.line
            );
        }
    }

    /// The reviewer's counter-example: verify line counting when
    /// overlap contains part of a line that continues into the
    /// next chunk.
    #[test]
    fn overlap_mid_line_line_numbers() {
        // Create content where a line spans a chunk boundary.
        // Use a large-file load with tiny threshold to force chunking.
        let mut content = Vec::new();
        content.extend_from_slice(b"short\n");
        // A long line that will span chunk boundaries
        content.extend_from_slice(b"AAAA_");
        for _ in 0..50 {
            content.extend_from_slice(b"BBBBBBBBBB"); // 500 bytes of B
        }
        content.extend_from_slice(b"_TARGET_HERE\n");
        content.extend_from_slice(b"after\n");

        let temp_dir = tempfile::TempDir::new().unwrap();
        let path = temp_dir.path().join("test.txt");
        std::fs::write(&path, &content).unwrap();
        let mut buffer = TextBuffer::load_from_file(&path, 10, test_fs()).unwrap();

        let state = scan_all(&mut buffer, make_regex("TARGET_HERE"), 100);
        assert_eq!(state.matches.len(), 1);
        let m = &state.matches[0];
        assert_eq!(m.line, 2, "TARGET_HERE is on line 2 (the long line)");
        assert_eq!(m.length, 11);

        // Also check "after" is on line 3
        let state2 = scan_all(&mut buffer, make_regex("after"), 100);
        assert_eq!(state2.matches.len(), 1);
        assert_eq!(state2.matches[0].line, 3);
    }

    /// Verify correct results when a match spans the overlap/chunk
    /// boundary (starts in overlap tail, ends in new chunk).
    #[test]
    fn match_spanning_chunk_boundary() {
        // Create content where "SPLIT" can appear at the boundary
        let mut content = Vec::new();
        content.extend_from_slice(b"line1\n");
        // Pad to push "SPLIT" near a chunk boundary
        for _ in 0..60 {
            content.extend_from_slice(b"XXXXXXXXXX"); // 600 bytes
        }
        content.extend_from_slice(b"SPLIT\n");
        content.extend_from_slice(b"end\n");

        let temp_dir = tempfile::TempDir::new().unwrap();
        let path = temp_dir.path().join("test.txt");
        std::fs::write(&path, &content).unwrap();
        let mut buffer = TextBuffer::load_from_file(&path, 10, test_fs()).unwrap();

        let state = scan_all(&mut buffer, make_regex("SPLIT"), 100);
        assert_eq!(state.matches.len(), 1, "SPLIT should be found exactly once");
        assert_eq!(state.matches[0].line, 2); // Still on line 2 (the long X line)
    }

    #[test]
    fn empty_buffer_no_matches() {
        let mut buf = make_buffer(b"");
        let state = scan_all(&mut buf, make_regex("anything"), 100);
        assert!(state.matches.is_empty());
        assert!(!state.capped);
    }

    #[test]
    fn single_line_no_newline() {
        let mut buf = make_buffer(b"hello world");
        let state = scan_all(&mut buf, make_regex("world"), 100);
        assert_eq!(state.matches.len(), 1);
        let m = &state.matches[0];
        assert_eq!(m.line, 1);
        assert_eq!(m.column, 7);
        assert_eq!(m.context, "hello world");
    }

    /// Verify that multiple matches on the same line get the same
    /// line number and correct columns.
    #[test]
    fn multiple_matches_same_line() {
        let mut buf = make_buffer(b"aa bb aa cc aa\nother\n");
        let state = scan_all(&mut buf, make_regex("aa"), 100);
        assert_eq!(state.matches.len(), 3);
        for m in &state.matches {
            assert_eq!(m.line, 1);
            assert_eq!(m.context, "aa bb aa cc aa");
        }
        assert_eq!(state.matches[0].column, 1);
        assert_eq!(state.matches[1].column, 7);
        assert_eq!(state.matches[2].column, 13);
    }
}

/// A search reaches what a lazily loaded file has not loaded yet, and sees
/// unsaved edits.
mod lazily_loaded_search {
    use super::*;

    fn lazily_loaded(content: &[u8]) -> (tempfile::TempDir, TextBuffer) {
        let temp_dir = tempfile::TempDir::new().unwrap();
        let path = temp_dir.path().join("big.txt");
        std::fs::write(&path, content).unwrap();
        let buf = TextBuffer::load_from_file(&path, 10, test_fs()).unwrap();
        (temp_dir, buf)
    }

    fn search(buf: &mut TextBuffer, pattern: &str) -> Vec<SearchMatch> {
        let regex = regex::bytes::Regex::new(pattern).unwrap();
        RegexSearch::new(&q(&regex, 32), 0..buf.len(), buf)
            .with_lines(1)
            .with_window(100)
            .run(buf, usize::MAX)
            .unwrap()
    }

    #[test]
    fn finds_matches_in_unloaded_regions() {
        let mut content = Vec::new();
        for i in 0..100 {
            content.extend_from_slice(format!("line {:03}\n", i).as_bytes());
        }
        let (_dir, mut buf) = lazily_loaded(&content);
        let matches = search(&mut buf, "line 050");
        assert_eq!(matches.len(), 1);
        assert_eq!(matches[0].line, 51);
        assert_eq!(matches[0].context, "line 050");
    }

    #[test]
    fn edited_lazily_loaded_buffer_finds_all_matches() {
        let mut content = Vec::new();
        for i in 0..50 {
            content.extend_from_slice(format!("target {:02}\n", i).as_bytes());
        }
        let (_dir, mut buf) = lazily_loaded(&content);
        buf.insert(0, "target XX\n");
        let matches = search(&mut buf, "target");
        assert_eq!(matches.len(), 51);
        assert_eq!(matches[0].context, "target XX");
        for (i, m) in matches.iter().enumerate() {
            assert_eq!(m.line, i + 1);
        }
    }
}

/// The LSP converter reads only the prefix before the cursor, and gets the
/// UTF-16 column right for multi-byte and astral characters.
#[test]
fn position_to_lsp_position_counts_utf16_from_the_line_start() {
    // "héllo" — é is 2 bytes / 1 UTF-16 unit; "𝄞" is 4 bytes / 2 units.
    let text = "ascii\nhéllo 𝄞 tail\nlast";
    let buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());

    let line1 = text.find("héllo").expect("line 1 present");
    assert_eq!(buffer.position_to_lsp_position(line1), (1, 0));

    // Just past "héllo " — 6 characters, all in the BMP.
    let after_word = line1 + "héllo ".len();
    assert_eq!(buffer.position_to_lsp_position(after_word), (1, 6));

    // Past the astral clef: 6 + 2 UTF-16 units.
    let after_clef = after_word + "𝄞".len();
    assert_eq!(buffer.position_to_lsp_position(after_clef), (1, 8));
}

/// A stretch the line-break search has already walked is not walked again —
/// and staying knowledgeable about one stretch does not cost the answer for
/// another.
///
/// On a file that is one enormous line, every layout question ends in the same
/// search ("is there a line break within reach?"), several times per frame and
/// per keystroke, and the answer is always no. The search records what it
/// learns on the piece tree's own per-piece line-feed counts as it crosses
/// them, so the second frame asks the tree instead of the file. Because the
/// record is per piece rather than one remembered span, scrolling to a distant
/// part of the file and back does not put the first stretch back to unknown.
#[test]
fn a_walked_stretch_is_not_walked_twice() {
    let file_size = LOAD_CHUNK_SIZE * 3;
    // One line: no break anywhere in three megabytes.
    let content = vec![b'x'; file_size];

    let tmp = tempfile::NamedTempFile::new().unwrap();
    std::fs::write(tmp.path(), &content).unwrap();

    let buffer = crate::model::piece_tree::StringBuffer::new_unloaded(
        0,
        tmp.path().to_path_buf(),
        0,
        file_size,
    );
    let piece_tree = PieceTree::new(BufferLocation::Stored(0), 0, file_size, None);
    let saved_root = piece_tree.root();
    let mut buf = TextBuffer {
        piece_tree,
        buffers: vec![buffer],
        next_buffer_id: 1,
        persistence: Persistence::new(
            test_fs(),
            Some(tmp.path().to_path_buf()),
            saved_root,
            Some(file_size),
        ),
        file_kind: BufferFileKind::new(true, false),
        format: BufferFormat::new(LineEnding::LF, Encoding::Utf8),
        version: 0,
        journal: None,
        config: BufferConfig::default(),
    };

    let cap = 256 * 1024;
    let far = LOAD_CHUNK_SIZE * 2 + 1000;

    // Walk near the start, then near the far end — two separate regions.
    assert_eq!(buf.next_line_start_within(0, cap), None);
    assert_eq!(buf.next_line_start_within(far, cap), None);

    // Ask about the first region again. Nothing about the file has changed and
    // nothing about it needs re-reading.
    crate::counters::work::reset();
    assert_eq!(buf.next_line_start_within(0, cap), None);
    let reread = crate::counters::work::buffer_bytes_read();
    assert_eq!(
        reread, 0,
        "re-asking where the first line break is read {reread} bytes; the search \
         already walked this stretch and recorded that it holds none"
    );

    // And the far region, which was walked second.
    crate::counters::work::reset();
    assert_eq!(buf.next_line_start_within(far, cap), None);
    let reread = crate::counters::work::buffer_bytes_read();
    assert_eq!(
        reread, 0,
        "re-asking at the far end read {reread} bytes; both stretches are known, \
         not just the most recent one"
    );

    // Backwards is the same search and shares the same knowledge. Starting far
    // enough in that the search window does not reach byte 0, which is itself a
    // line start and would end the search on structure rather than knowledge.
    crate::counters::work::reset();
    assert_eq!(buf.prev_line_start_within(cap * 2, cap), None);
    let reread = crate::counters::work::buffer_bytes_read();
    assert_eq!(
        reread, 0,
        "searching backwards over an already-walked stretch read {reread} bytes"
    );
}

/// What the search learnt survives typing, including typing somewhere else.
///
/// Inserting text with no line break in it cannot introduce one, and the piece
/// tree already knows how to carry line-feed counts across an edit: the pieces
/// the insertion splits get counted from the text that made them, and every
/// piece it did not touch keeps the count it had. So a keystroke near the top
/// of a huge line does not make the frame rediscover the rest of it.
#[test]
fn typing_does_not_forget_where_the_line_breaks_are_not() {
    let file_size = LOAD_CHUNK_SIZE * 3;
    let content = vec![b'x'; file_size];

    let tmp = tempfile::NamedTempFile::new().unwrap();
    std::fs::write(tmp.path(), &content).unwrap();

    let buffer = crate::model::piece_tree::StringBuffer::new_unloaded(
        0,
        tmp.path().to_path_buf(),
        0,
        file_size,
    );
    let piece_tree = PieceTree::new(BufferLocation::Stored(0), 0, file_size, None);
    let saved_root = piece_tree.root();
    let mut buf = TextBuffer {
        piece_tree,
        buffers: vec![buffer],
        next_buffer_id: 1,
        persistence: Persistence::new(
            test_fs(),
            Some(tmp.path().to_path_buf()),
            saved_root,
            Some(file_size),
        ),
        file_kind: BufferFileKind::new(true, false),
        format: BufferFormat::new(LineEnding::LF, Encoding::Utf8),
        version: 0,
        journal: None,
        config: BufferConfig::default(),
    };

    let cap = 256 * 1024;
    // The stretch the viewport is looking at, well past the start of the file.
    let viewport = LOAD_CHUNK_SIZE * 2 + 1000;
    assert_eq!(buf.next_line_start_within(viewport, cap), None);

    // Type a character somewhere else entirely — a megabyte above.
    buf.insert_bytes(1000, b"h".to_vec());

    crate::counters::work::reset();
    assert_eq!(buf.next_line_start_within(viewport + 1, cap), None);
    let reread = crate::counters::work::buffer_bytes_read();
    assert_eq!(
        reread, 0,
        "a keystroke a megabyte away cost the viewport {reread} bytes of \
         rediscovering that the line it is drawing still has no break in it"
    );

    // An inserted break is found, though — knowledge is not a licence to lie.
    buf.insert_bytes(viewport + 100, b"\n".to_vec());
    assert_eq!(
        buf.next_line_start_within(viewport + 1, cap),
        Some(viewport + 101)
    );
}

/// A buffer backed by a hot-exit entry records its save there before
/// writing, so the entry reads as superseded the moment the file is written
/// — before anything has had a chance to delete it (issue #3626). The
/// entry is then spent, and the buffer lets go of it.
#[test]
fn test_save_records_itself_in_the_hot_exit_entry() {
    use crate::recovery_types::{HotExitEntry, RecoveryEntry, RecoveryMetadata};
    use tempfile::TempDir;

    let temp_dir = TempDir::new().unwrap();
    let meta_path = temp_dir.path().join("unsaved_1.meta.json");
    let metadata = RecoveryMetadata::new(None, None, 5, Some(1), None, 1, 0, None);
    std::fs::write(&meta_path, serde_json::to_vec(&metadata).unwrap()).unwrap();
    let file_path = temp_dir.path().join("saved.txt");

    let mut buffer = TextBuffer::empty(test_fs());
    buffer.insert(0, "hello");
    buffer.set_backed_by(HotExitEntry::new("unsaved_1", &meta_path));

    buffer
        .save_to_file(&file_path, &temp_dir.path().join("recovery"))
        .unwrap();

    let entry = RecoveryEntry {
        id: "unsaved_1".to_string(),
        metadata: serde_json::from_slice(&std::fs::read(&meta_path).unwrap()).unwrap(),
        content_path: temp_dir.path().join("unsaved_1.content"),
        metadata_path: meta_path,
    };
    assert_eq!(
        entry.metadata.saving.as_ref().map(|s| s.path.as_path()),
        Some(file_path.as_path())
    );
    assert!(entry.superseded_by_save());
    assert!(buffer.hot_exit_entry().is_none());
}

/// A save that fails takes its record back: the entry is the unsaved work
/// again, and stays the buffer's.
#[test]
fn test_failed_save_leaves_the_hot_exit_entry_as_unsaved_work() {
    use crate::recovery_types::{HotExitEntry, RecoveryMetadata};
    use tempfile::TempDir;

    let temp_dir = TempDir::new().unwrap();
    let meta_path = temp_dir.path().join("unsaved_1.meta.json");
    let metadata = RecoveryMetadata::new(None, None, 5, Some(1), None, 1, 0, None);
    std::fs::write(&meta_path, serde_json::to_vec(&metadata).unwrap()).unwrap();
    let before = std::fs::read(&meta_path).unwrap();
    // No such directory, so the write fails
    let file_path = temp_dir.path().join("missing").join("saved.txt");

    let mut buffer = TextBuffer::empty(test_fs());
    buffer.insert(0, "hello");
    let entry = HotExitEntry::new("unsaved_1", &meta_path);
    buffer.set_backed_by(entry.clone());

    assert!(buffer
        .save_to_file(&file_path, &temp_dir.path().join("recovery"))
        .is_err());

    let metadata: RecoveryMetadata =
        serde_json::from_slice(&std::fs::read(&meta_path).unwrap()).unwrap();
    assert!(metadata.saving.is_none());
    assert_eq!(
        serde_json::from_slice::<serde_json::Value>(&std::fs::read(&meta_path).unwrap()).unwrap(),
        serde_json::from_slice::<serde_json::Value>(&before).unwrap()
    );
    assert_eq!(buffer.hot_exit_entry(), Some(&entry));
}

/// `find_regex_matches` gives exactly what `find_iter` over the
/// whole text gives, on an edited buffer (many piece-tree leaves) larger than
/// several windows: matches spanning leaves and window edges, case folding,
/// whole words, overlapping candidates, empty matches, and a match longer
/// than a window.
#[test]
fn find_regex_matches_agrees_with_find_iter() {
    let mut text = String::new();
    let mut i = 0;
    while text.len() < LOAD_CHUNK_SIZE * 2 {
        let word = if i % 2 == 0 { "Source" } else { "sOURCE" };
        text.push_str(&format!("line {i}: {word} concat cat cats xaaaaa\n"));
        i += 1;
    }
    text.push_str(&"b".repeat(LOAD_CHUNK_SIZE + LOAD_CHUNK_SIZE / 2));
    text.push_str("\nend cat\n");
    let mut buf = TextBuffer::from_bytes(text.into_bytes(), test_fs());
    // Edit it, so the piece tree has short leaves throughout.
    for at in [5, 300, 70_000, LOAD_CHUNK_SIZE - 1, LOAD_CHUNK_SIZE + 3] {
        buf.insert(at, "cat ");
    }
    let len = buf.len();
    let whole = buf.get_text_range_mut(0, len).unwrap();

    for pattern in ["(?i)source", r"\bcat\b", "aa", "b+", "(?m)^", "(?m)$", "x?"] {
        let re = regex::bytes::Regex::new(pattern).unwrap();
        let expected: Vec<(usize, usize)> =
            re.find_iter(&whole).map(|m| (m.start(), m.len())).collect();
        let found = buf
            .find_regex_matches(&q(&re, 4096), 0..len, usize::MAX)
            .unwrap();
        assert_eq!(found.len(), expected.len(), "pattern {pattern}");
        assert!(found == expected, "pattern {pattern}: matches differ");
        assert_eq!(
            buf.find_regex_matches(&q(&re, 4096), 0..len, 3).unwrap(),
            expected[..3.min(expected.len())],
            "pattern {pattern} with a limit"
        );
    }
}

/// A match that runs past the end of the range is not one of its matches,
/// and the search ends rather than re-reading for it.
#[test]
fn find_regex_matches_stops_at_the_range_end() {
    let mut buf = TextBuffer::from_bytes(b"xx hello yy".to_vec(), test_fs());
    let re = regex::bytes::Regex::new("hello").unwrap();
    assert!(buf
        .find_regex_matches(&q(&re, 20), 0..5, usize::MAX)
        .unwrap()
        .is_empty());
    let re = regex::bytes::Regex::new("aa").unwrap();
    let mut buf = TextBuffer::from_bytes(b"aaaaa".to_vec(), test_fs());
    assert_eq!(
        buf.find_regex_matches(&q(&re, 8), 0..3, usize::MAX)
            .unwrap(),
        vec![(0, 2)]
    );
}

/// Property tests for `find_regex_matches`: whatever the text, the
/// piece-tree layout, the window size and the pattern, it finds exactly what a
/// regex over the whole text finds.
mod regex_matches_loading {
    use super::*;
    use proptest::prelude::*;

    /// Patterns covering literals, case folding, whole words, alternation,
    /// greedy runs, multi-byte text and empty matches.
    const PATTERNS: &[&str] = &[
        "a", "ab", "(?i)ab", r"\bab\b", "ab|b", "a+", r"\s+", "é", "(?i)É", "(?m)^", "(?m)$",
        "(?m)^a", "b?", "[^\n]{5}",
    ];

    /// The reference: the regex run over the whole text with full context,
    /// from `range.start`, taking matches inside `range` by the same rules.
    fn reference(
        re: &regex::bytes::Regex,
        text: &[u8],
        range: Range<usize>,
    ) -> Vec<(usize, usize)> {
        let end = range.end.min(text.len());
        let at_text_end = end == text.len();
        let mut out: Vec<(usize, usize)> = Vec::new();
        let mut at = range.start;
        while at <= text.len() {
            let Some(m) = re.find_at(text, at) else { break };
            if m.start() > end || m.end() > end || (m.start() == end && !at_text_end) {
                break;
            }
            if m.is_empty() && out.last().is_some_and(|&(s, l)| s + l == m.start()) {
                at = m.start() + 1;
                continue;
            }
            out.push((m.start(), m.len()));
            at = if m.is_empty() { m.end() + 1 } else { m.end() };
        }
        out
    }

    fn text_strategy() -> impl Strategy<Value = String> {
        prop::collection::vec(
            prop::sample::select(vec!["a", "b", "A", "B", " ", "\n", "é", "É"]),
            0..300,
        )
        .prop_map(|parts| parts.concat())
    }

    /// Inserts at fractional positions, snapped to char boundaries, so the
    /// piece tree is split into many short leaves.
    fn edits_strategy() -> impl Strategy<Value = Vec<(u16, String)>> {
        prop::collection::vec(
            (
                any::<u16>(),
                text_strategy().prop_map(|s| s.chars().take(6).collect()),
            ),
            0..12,
        )
    }

    fn edited_buffer(text: &str, edits: &[(u16, String)]) -> (TextBuffer, Vec<u8>) {
        let mut buf = TextBuffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let mut model = text.to_string();
        for (frac, ins) in edits {
            let mut at = model.len() * (*frac as usize) / (u16::MAX as usize);
            while !model.is_char_boundary(at) {
                at -= 1;
            }
            buf.insert(at, ins);
            model.insert_str(at, ins);
        }
        (buf, model.into_bytes())
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(256))]

        #[test]
        fn prop_whole_range_matches_find_iter(
            text in text_strategy(),
            edits in edits_strategy(),
            pattern in prop::sample::select(PATTERNS),
            window in 1usize..48,
        ) {
            let (mut buf, model) = edited_buffer(&text, &edits);
            prop_assert_eq!(buf.get_text_range_mut(0, buf.len()).unwrap(), model.clone());
            let re = regex::bytes::Regex::new(pattern).unwrap();
            let expected: Vec<(usize, usize)> =
                re.find_iter(&model).map(|m| (m.start(), m.len())).collect();
            let len = buf.len();
            let found = buf.find_regex_matches_in_windows(&q(&re, 8), 0..len, usize::MAX, window).unwrap();
            prop_assert_eq!(found, expected);
        }

        #[test]
        fn prop_sub_range_and_limit_match_the_reference(
            text in text_strategy(),
            edits in edits_strategy(),
            pattern in prop::sample::select(PATTERNS),
            window in 1usize..48,
            from in any::<u16>(),
            to in any::<u16>(),
            limit in 0usize..6,
        ) {
            let (mut buf, model) = edited_buffer(&text, &edits);
            let len = model.len();
            let (a, b) = (len * from as usize / 65535, len * to as usize / 65535);
            let range = a.min(b)..a.max(b);
            let re = regex::bytes::Regex::new(pattern).unwrap();
            let expected = reference(&re, &model, range.clone());
            let found = buf
                .find_regex_matches_in_windows(&q(&re, 8), range.clone(), usize::MAX, window)
                .unwrap();
            prop_assert_eq!(&found, &expected);
            let limited = buf
                .find_regex_matches_in_windows(&q(&re, 8), range, limit, window)
                .unwrap();
            prop_assert_eq!(&limited[..], &expected[..limit.min(expected.len())]);
        }
    }

    /// The 1-based line and column of `start`, and its line's text, as
    /// counted over the whole text.
    fn line_info(text: &[u8], start: usize) -> (usize, usize, String) {
        let line = 1 + text[..start].iter().filter(|&&b| b == b'\n').count();
        let line_start = text[..start]
            .iter()
            .rposition(|&b| b == b'\n')
            .map_or(0, |p| p + 1);
        let line_end = text[start..]
            .iter()
            .position(|&b| b == b'\n')
            .map_or(text.len(), |p| start + p);
        let context = String::from_utf8_lossy(&text[line_start..line_end]).into_owned();
        (line, start - line_start + 1, context)
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(256))]

        /// Run a step at a time — any byte budget, any number of matches per
        /// step — a search finds what one pass over the whole text does,
        /// each match on the line and column counted over the whole text.
        #[test]
        fn prop_stepped_search_matches_one_pass_with_lines(
            text in text_strategy(),
            edits in edits_strategy(),
            pattern in prop::sample::select(PATTERNS),
            window in 1usize..48,
            steps in prop::collection::vec((1usize..64, 1usize..4), 1..32),
        ) {
            let (mut buf, model) = edited_buffer(&text, &edits);
            let re = regex::bytes::Regex::new(pattern).unwrap();
            let expected = reference(&re, &model, 0..model.len());
            let mut search = RegexSearch::new(&q(&re, 8), 0..buf.len(), &buf)
                .with_lines(1)
                .with_window(window);
            let mut found = Vec::new();
            for (n, &(bytes, limit)) in steps.iter().cycle().enumerate() {
                if search.is_done() {
                    break;
                }
                prop_assert!(n < 100_000, "the search never finished");
                found.extend(search.step(&mut buf, bytes, limit).unwrap());
            }
            let got: Vec<(usize, usize)> =
                found.iter().map(|m| (m.byte_offset, m.length)).collect();
            prop_assert_eq!(&got, &expected);
            for m in &found {
                let (line, column, context) = line_info(&model, m.byte_offset);
                prop_assert_eq!((m.line, m.column), (line, column));
                // The context is the whole line (each is shorter than
                // MATCH_CONTEXT), wherever the windows fell.
                prop_assert_eq!(&m.context, &context);
                prop_assert_eq!(m.context_offset, m.column - 1);
            }
        }

        /// With a window holding the whole text, each match's context is its
        /// whole line.
        #[test]
        fn prop_context_is_the_matched_line(
            text in text_strategy(),
            edits in edits_strategy(),
            pattern in prop::sample::select(PATTERNS),
        ) {
            let (mut buf, model) = edited_buffer(&text, &edits);
            let re = regex::bytes::Regex::new(pattern).unwrap();
            let len = buf.len();
            let found = RegexSearch::new(&q(&re, 8), 0..len, &buf)
                .with_lines(1)
                .run(&mut buf, usize::MAX)
                .unwrap();
            for m in &found {
                let (line, column, context) = line_info(&model, m.byte_offset);
                prop_assert_eq!((m.line, m.column), (line, column));
                prop_assert_eq!(&m.context, &context);
            }
        }
    }

    proptest! {
        // A lazily loaded file on disk, MB scale: keep the case count modest.
        #![proptest_config(ProptestConfig::with_cases(12))]

        /// With the real window, on a file whose pieces are not loaded yet:
        /// the same matches as over the whole text, read from disk only as
        /// the search goes, and the text is unchanged afterwards.
        #[test]
        fn prop_lazily_loaded_file_matches_find_iter(
            extra in 0usize..(2 * LOAD_CHUNK_SIZE),
            stride in 7usize..4000,
            pattern in prop::sample::select(&["(?i)cat", r"\bcat\b", "(?m)^c", "t+"][..]),
        ) {
            let size = LOAD_CHUNK_SIZE + extra;
            let mut content = Vec::with_capacity(size + 8);
            let mut i = 0usize;
            while content.len() < size {
                content.extend_from_slice(match i % 4 { 0 => b"Cat", 1 => b"cats", 2 => b"\n", _ => b" cat " });
                content.extend(std::iter::repeat_n(b'x', i % stride));
                i += 1;
            }
            let tmp = tempfile::NamedTempFile::new().unwrap();
            std::fs::write(tmp.path(), &content).unwrap();
            let mut buf = super::rebuild_pristine_saved_root_tests::large_file_buffer_unloaded(
                tmp.path(),
                content.len(),
            );
            let re = regex::bytes::Regex::new(pattern).unwrap();
            let expected: Vec<(usize, usize)> =
                re.find_iter(&content).map(|m| (m.start(), m.len())).collect();
            let len = buf.len();
            let found = buf.find_regex_matches(&q(&re, 4096), 0..len, usize::MAX).unwrap();
            prop_assert_eq!(found, expected);
            prop_assert_eq!(buf.get_text_range_mut(0, len).unwrap(), content);
        }
    }

    /// A match starting where the last one ended, running on past the
    /// window that found the last one, is found by the next window.
    #[test]
    fn back_to_back_matches_across_a_window_boundary() {
        let re = regex::bytes::Regex::new("abcdef").unwrap();
        let mut text = vec![b'X'; LOAD_CHUNK_SIZE - 6];
        text.extend_from_slice(b"abcdefabcdef");
        let mut buf = TextBuffer::from_bytes(text, test_fs());
        let len = buf.len();
        assert_eq!(
            buf.find_regex_matches(&q(&re, 24), 0..len, usize::MAX)
                .unwrap(),
            vec![(LOAD_CHUNK_SIZE - 6, 6), (LOAD_CHUNK_SIZE, 6)]
        );
    }

    /// A match's context is its line, wherever the windows fell; on a long
    /// line, `MATCH_CONTEXT` bytes of it on each side of the match, cut
    /// where a character starts, with `context_offset` saying where the
    /// match is.
    #[test]
    fn context_is_the_line_around_the_match() {
        let re = regex::bytes::Regex::new("needle").unwrap();
        let search = |text: &str, window: usize| {
            let mut buf = TextBuffer::from_bytes(text.as_bytes().to_vec(), test_fs());
            let len = buf.len();
            RegexSearch::new(&q(&re, 8), 0..len, &buf)
                .with_lines(1)
                .with_window(window)
                .run(&mut buf, usize::MAX)
                .unwrap()
        };

        // The line began in an earlier window and runs on past this one.
        let line = format!("{}needle{}", "x".repeat(90), "y".repeat(10));
        let found = search(&format!("top\n{line}\nend"), 40);
        assert_eq!(found.len(), 1);
        assert_eq!((found[0].line, found[0].column), (2, 91));
        assert_eq!(found[0].context, line);
        assert_eq!(found[0].context_offset, 90);

        // A long line of 3-byte characters: cut short on both sides, at
        // character boundaries.
        let euro = "\u{20ac}";
        let found = search(
            &format!("{}needle{}", euro.repeat(2000), euro.repeat(2000)),
            64,
        );
        assert_eq!(found[0].column, 6001);
        assert_eq!(
            found[0].context,
            format!("{}needle{}", euro.repeat(1365), euro.repeat(1365))
        );
        assert_eq!(found[0].context_offset, 1365 * 3);
        assert!(found[0].context_offset <= MATCH_CONTEXT);
    }

    #[test]
    fn edge_cases() {
        let re = regex::bytes::Regex::new("ab").unwrap();
        let empty = regex::bytes::Regex::new("(?m)^").unwrap();

        // An empty buffer, an empty range, a range past the end, a zero limit.
        let mut buf = TextBuffer::from_bytes(Vec::new(), test_fs());
        assert!(buf
            .find_regex_matches(&q(&re, 8), 0..0, usize::MAX)
            .unwrap()
            .is_empty());
        assert_eq!(
            buf.find_regex_matches(&q(&empty, 8), 0..0, usize::MAX)
                .unwrap(),
            vec![(0, 0)],
            "an empty buffer has one line start"
        );
        let mut buf = TextBuffer::from_bytes(b"ab ab".to_vec(), test_fs());
        assert!(buf
            .find_regex_matches(&q(&re, 8), 2..2, usize::MAX)
            .unwrap()
            .is_empty());
        assert!(buf
            .find_regex_matches(&q(&re, 8), 9..20, usize::MAX)
            .unwrap()
            .is_empty());
        assert!(buf
            .find_regex_matches(&q(&re, 8), 0..5, 0)
            .unwrap()
            .is_empty());
        assert_eq!(
            buf.find_regex_matches(&q(&re, 8), 0..5, 1).unwrap(),
            vec![(0, 2)]
        );

        // A match must lie wholly inside the range.
        assert_eq!(
            buf.find_regex_matches(&q(&re, 8), 0..4, usize::MAX)
                .unwrap(),
            vec![(0, 2)]
        );
        assert_eq!(
            buf.find_regex_matches(&q(&re, 8), 1..5, usize::MAX)
                .unwrap(),
            vec![(3, 2)]
        );

        // An empty match at the end of the range counts only at the buffer's end.
        let mut buf = TextBuffer::from_bytes(b"x\ny\n".to_vec(), test_fs());
        assert_eq!(
            buf.find_regex_matches(&q(&empty, 8), 0..4, usize::MAX)
                .unwrap(),
            vec![(0, 0), (2, 0), (4, 0)]
        );
        assert_eq!(
            buf.find_regex_matches(&q(&empty, 8), 0..2, usize::MAX)
                .unwrap(),
            vec![(0, 0)]
        );

        // A range starting past the end holds nothing, not even the empty
        // match at the buffer's end (query-replace's `n` past it wraps).
        let dollar = regex::bytes::Regex::new("(?m)$").unwrap();
        let mut buf = TextBuffer::from_bytes(b"a\nb".to_vec(), test_fs());
        assert!(buf
            .find_regex_matches(&q(&dollar, 8), 4..9, usize::MAX)
            .unwrap()
            .is_empty());
        assert_eq!(
            buf.find_regex_matches(&q(&dollar, 8), 3..3, usize::MAX)
                .unwrap(),
            vec![(3, 0)]
        );

        // An overlap longer than the window still moves forward.
        let mut buf = TextBuffer::from_bytes(b"xxxxxxxxab".to_vec(), test_fs());
        let len = buf.len();
        assert_eq!(
            buf.find_regex_matches_in_windows(&q(&re, 64), 0..len, usize::MAX, 1)
                .unwrap(),
            vec![(8, 2)]
        );
    }
}

/// An undo snapshot shares the loaded chunks' bytes with the live buffer
/// instead of copying them: a replace-all takes two snapshots, and copies
/// held about three times a fully loaded file in memory (#3642). Editing
/// after the snapshot leaves the snapshot's content as it was.
#[test]
fn snapshot_shares_loaded_chunks_and_survives_later_edits() {
    let mut buffer = TextBuffer::from_bytes(b"hello\nworld\n".to_vec(), test_fs());
    let snapshot = buffer.snapshot_buffer_state();

    let mut shared = 0;
    for (live, saved) in buffer.buffers.iter().zip(snapshot.buffers.iter()) {
        if let (BufferData::Loaded { data: a, .. }, BufferData::Loaded { data: b, .. }) =
            (&live.data, &saved.data)
        {
            assert!(Arc::ptr_eq(a, b), "buffer {} was copied", live.id);
            shared += 1;
        }
    }
    assert!(shared > 0, "no loaded buffer to share");

    buffer.insert(5, " there");
    buffer.insert(buffer.len(), "!");
    assert_eq!(buffer.to_string().unwrap(), "hello there\nworld\n!");

    buffer.restore_buffer_state(&snapshot);
    assert_eq!(buffer.to_string().unwrap(), "hello\nworld\n");
}

/// A buffer built from a document image holds the image's text, not the
/// file's: the file changed since the image was taken, and the buffer
/// starts unmodified with the image's text as the saved one.
#[test]
fn a_buffer_from_a_document_image_holds_its_text_not_the_files() {
    let tmp = tempfile::NamedTempFile::new().unwrap();
    std::fs::write(tmp.path(), b"the file now\n").unwrap();
    let image = DocumentImage {
        path: tmp.path().to_path_buf(),
        content: DocumentContent::Text(b"first\nsecond\n".to_vec()),
        encoding: Encoding::Utf8,
        line_ending: LineEnding::CRLF,
        line_endings_normalized: false,
        binary: false,
        large: false,
    };
    let buffer = TextBuffer::from_document(image, 1024, test_fs());
    assert_eq!(buffer.to_string().unwrap(), "first\nsecond\n");
    assert_eq!(buffer.line_count(), Some(3));
    assert_eq!(buffer.line_ending(), LineEnding::CRLF);
    assert_eq!(buffer.file_path(), Some(tmp.path()));
    assert!(!buffer.is_modified());
    assert!(!buffer.is_large_file());
}

/// A large file's image is its first `len` bytes, read as they are viewed:
/// the buffer is as long as the image says, whatever the file grew to.
#[test]
fn a_large_document_image_reads_the_files_first_bytes_lazily() {
    let tmp = tempfile::NamedTempFile::new().unwrap();
    std::fs::write(tmp.path(), b"0123456789 and what was written after").unwrap();
    let image = DocumentImage {
        path: tmp.path().to_path_buf(),
        content: DocumentContent::File { len: 10 },
        encoding: Encoding::Utf8,
        line_ending: LineEnding::LF,
        line_endings_normalized: false,
        binary: false,
        large: true,
    };
    let mut buffer = TextBuffer::from_document(image, 4, test_fs());
    assert!(buffer.is_large_file());
    assert_eq!(buffer.len(), 10);
    assert_eq!(buffer.get_text_range_mut(0, 10).unwrap(), b"0123456789");
    assert!(!buffer.is_modified());
}

/// What a large file is read as: its bytes, when they need no converting.
#[test]
fn only_files_whose_bytes_are_their_text_are_read_lazily() {
    assert!(reads_lazily(Encoding::Utf8, false));
    assert!(reads_lazily(Encoding::Ascii, false));
    assert!(reads_lazily(Encoding::Latin1, true));
    assert!(!reads_lazily(Encoding::Latin1, false));
}
