// Common test utilities

#[cfg(test)]
#[allow(dead_code)]
pub mod blog_showcase;
#[cfg(test)]
#[allow(dead_code)]
pub mod context_menu;
#[cfg(test)]
#[allow(dead_code)]
pub mod daemon;
#[cfg(test)]
#[allow(dead_code)]
pub mod dialog;
#[cfg(test)]
#[allow(dead_code)]
pub mod dormant_ssh;
#[cfg(test)]
#[allow(dead_code)]
pub mod explorer;
#[cfg(test)]
#[allow(dead_code)]
pub mod fake_lsp;
#[cfg(test)]
#[allow(dead_code)]
pub mod fixtures;
#[cfg(test)]
#[allow(dead_code)]
pub mod git_test_helper;
#[cfg(test)]
#[allow(dead_code)]
pub mod global_state;
#[cfg(test)]
#[allow(dead_code)]
pub mod harness;
#[cfg(test)]
#[allow(dead_code)]
pub mod launch_form;
#[cfg(test)]
#[allow(dead_code)]
pub mod pty;
#[cfg(test)]
#[allow(dead_code)]
pub mod relayed_authority;
#[cfg(test)]
#[allow(dead_code)]
pub mod remote_fs;
#[cfg(test)]
#[allow(dead_code)]
pub mod scenario;
#[cfg(test)]
#[allow(dead_code)]
pub mod scrollbar;
#[cfg(test)]
#[allow(dead_code)]
pub mod sidebar;
#[cfg(test)]
#[allow(dead_code)]
pub mod timing;
#[cfg(test)]
#[allow(dead_code)]
pub mod tracing;
#[cfg(test)]
#[allow(dead_code)]
pub mod visual_testing;

// Note: Visual regression tests write their own documentation files independently.
// No destructor needed - each test is self-contained and parallel-safe.
