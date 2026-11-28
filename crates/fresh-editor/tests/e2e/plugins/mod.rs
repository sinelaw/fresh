//! Plugin-related E2E tests
//! These tests are only compiled when the "plugins" feature is enabled.

pub mod after_file_open_preview;
pub mod agent_dev_loop;
pub mod asm_lsp_config;
pub mod audit_mode;
pub mod authority_snapshot;
#[cfg(unix)]
pub mod background_process_kill;
#[cfg(unix)]
pub mod background_process_running;
pub mod buffer_info_splits;
pub mod buffer_modified_hook;
pub mod command_keybinding_editor;
pub mod compare_files;
pub mod config_changed_adoption;
pub mod context_menu_items;
pub mod csharp_restore_trust;
pub mod dashboard;
pub mod hostile_plugin;
// The three modules below drive the in-tree fake-devcontainer
// CLI (a bash script under `scripts/fake-devcontainer/bin/`).
// Native Windows can't execute `#!/usr/bin/env bash` shebangs
// and the harness helper (`HarnessOptions::with_fake_devcontainer`)
// uses POSIX PATH separators. The other devcontainer test files
// stay on every OS — they exercise plugin wiring through the
// editor's command channel and don't shell out.
#[cfg(unix)]
pub mod devcontainer_attach_e2e;
pub mod devcontainer_build_log_dir;
pub mod devcontainer_failed_attach_popup;
#[cfg(unix)]
pub mod devcontainer_lsp_definition;
pub mod devcontainer_ports_panel;
pub mod devcontainer_run_lifecycle;
#[cfg(unix)]
pub mod devcontainer_spec_conformance;
#[cfg(unix)]
pub mod devcontainer_spec_repros;
pub mod devcontainer_usability_repros;
pub mod diagnostics_panel_bugs;
pub mod diagnostics_panel_jump;
pub mod diff_cursor;
pub mod env_manager;
pub mod file_explorer_slots;
pub mod find_file;
pub mod git;
pub mod git_log_current_file;
pub mod git_log_diff_highlight_offset;
pub mod git_log_hostile_diff_config;
pub mod git_log_indent_guide;
pub mod git_log_split_tab_focus;
pub mod git_statusbar;
pub mod goto_with_selection;
pub mod gutter;
pub mod init_script;
pub mod language_pack;
pub mod live_diff;
pub mod load_from_buffer;
pub mod lsp_find_references;
pub mod lsp_navigation;
pub mod open_in_default_app;
pub mod orchestrator_attach_worktree;
pub mod orchestrator_discover_sessions;
pub mod orchestrator_machines;
pub mod orchestrator_new_dialog;
pub mod orchestrator_new_session_renders;
pub mod orchestrator_open_cross_project;
pub mod orchestrator_plugin_api;
pub mod package_manager;
pub mod plugin;
pub mod plugin_action_macro_replay;
pub mod plugin_authoring;
pub mod plugin_config_changed_hook;
pub mod plugin_config_map;
pub mod plugin_config_registration;
pub mod plugin_key_hold;
pub mod plugin_keybinding_execution;
pub mod plugin_snapshot_idle;
pub mod plugin_snapshot_scaling;
pub mod plugin_text_property_freshness;
pub mod plugins_dir_in_working_dir;
pub mod review_and_git_log_commands;
pub mod review_diff_collapsed_paging;
pub mod review_diff_cursor_and_layout;
pub mod review_diff_group_host_pane;
pub mod review_diff_hunk_parity;
pub mod review_diff_layout_bench;
pub mod review_diff_line_staging;
pub mod review_diff_non_ascii_offsets;
pub mod review_diff_ux_bugs;
pub mod review_diff_verbatim_stream;
pub mod set_split_ratio_leaf;
pub mod tab_actions;
pub mod terminal_hooks;
pub mod theme_editor;
pub mod theme_editor_preview;
pub mod theme_editor_structured;
pub mod timer_macro_recording;
pub mod trust_lockdown;
pub mod unified_keybindings;
pub mod vi_mode_autostart;
pub mod vi_mode_input_mode;
pub mod watch_path;
pub mod welcome_screen;
