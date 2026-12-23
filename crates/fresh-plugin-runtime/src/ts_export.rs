//! TypeScript type generation using ts-rs
//!
//! This module collects all API types with `#[derive(TS)]` and generates
//! TypeScript declarations that are combined with the proc macro output.
//! The generated TypeScript is validated and formatted using oxc.
//!
//! Types are automatically collected based on `JSEDITORAPI_REFERENCED_TYPES`
//! from the proc macro, so when you add a new type to method signatures,
//! it will automatically be included if it has `#[derive(TS)]`.

use oxc_allocator::Allocator;
use oxc_codegen::Codegen;
use oxc_parser::Parser;
use oxc_span::SourceType;
use ts_rs::{Config as TsConfig, TS};

use fresh_core::api::{
    ActionPopupAction, ActionPopupOptions, ActionSpec, AnimationRect, BackgroundProcessResult,
    BufferGroupResult, BufferGroupTitleSegment, BufferInfo, BufferSavedDiff, CompareHunk,
    CompareResult, CompareSide, CompositeHunk, CompositeLayoutConfig, CompositePaneStyle,
    CompositeSourceConfig, ConfirmButton, ConfirmOptions, CreateCompositeBufferOptions,
    CreateTerminalOptions, CreateVirtualBufferInExistingSplitOptions,
    CreateVirtualBufferInSplitOptions, CreateVirtualBufferOptions, CursorInfo, DiffBaselineResult,
    DirEntry, EditRule, EditRuleSet, EditRuleTrigger, FormatterPackConfig, GrammarInfoSnapshot,
    GrepMatch, JsDiagnostic, JsPosition, JsRange, JsTextPropertyEntry, KeyEventPayload,
    LanguagePackConfig, LayoutHints, LineDiffHunk, LspServerPackConfig, OverlayColorSpec,
    OverlayOptions, PluginAnimationEdge, PluginAnimationKind, ProcessLimitsPackConfig,
    ReleaseNotes, RemoteBackendInfo, RenderedCell, RenderedPane, RenderedRow, ReplaceResult,
    ScreenSize, ScrollbarMarker, SearchTakeResult, SpawnResult, SplitSnapshot, TerminalResult,
    TerminalScreen, TextPropertiesAtCursor, TokenColor, TsHighlightSpan, ViewTokenStyle,
    ViewTokenWire, ViewTokenWireKind, ViewportInfo, VirtualBufferResult, WindowInfo,
};
use fresh_core::command::Suggestion;
use fresh_core::file_explorer::{
    FileExplorerDecoration, FileExplorerLeadingSlot, FileExplorerSlotEntry, FileExplorerTooltip,
    FileExplorerTrailingSlot,
};
use fresh_core::text_property::InlineOverlay;

/// Get the TypeScript declaration for a type by name
///
/// Returns None if the type is not known (not registered in this mapping).
/// Add new types here when they're added to api.rs with `#[derive(TS)]`.
/// A ts-rs declaration with the type's Rust doc comment as its JSDoc.
fn decl_with_docs<T: TS>(cfg: &TsConfig) -> String {
    format!("{}{}", T::docs().unwrap_or_default(), T::decl(cfg))
}

fn get_type_decl(type_name: &str) -> Option<String> {
    let cfg = TsConfig::default();
    // Map TypeScript type names to their ts-rs declarations
    // The type name should match either the Rust struct name or the ts(rename = "...") value
    match type_name {
        // Animation types
        "AnimationRect" => Some(decl_with_docs::<AnimationRect>(&cfg)),
        "PluginAnimationEdge" => Some(decl_with_docs::<PluginAnimationEdge>(&cfg)),
        "PluginAnimationKind" => Some(decl_with_docs::<PluginAnimationKind>(&cfg)),

        // Core types
        "WindowId" => Some(decl_with_docs::<fresh_core::WindowId>(&cfg)),
        "BufferInfo" => Some(decl_with_docs::<BufferInfo>(&cfg)),
        "WindowInfo" => Some(decl_with_docs::<WindowInfo>(&cfg)),
        "RemoteBackendInfo" => Some(decl_with_docs::<RemoteBackendInfo>(&cfg)),
        "CursorInfo" => Some(decl_with_docs::<CursorInfo>(&cfg)),
        "ViewportInfo" => Some(decl_with_docs::<ViewportInfo>(&cfg)),
        "ScreenSize" => Some(decl_with_docs::<ScreenSize>(&cfg)),
        "RenderedPane" => Some(decl_with_docs::<RenderedPane>(&cfg)),
        "RenderedRow" => Some(decl_with_docs::<RenderedRow>(&cfg)),
        "RenderedCell" => Some(decl_with_docs::<RenderedCell>(&cfg)),
        "ReleaseNotes" => Some(decl_with_docs::<ReleaseNotes>(&cfg)),
        "KeyEventPayload" => Some(decl_with_docs::<KeyEventPayload>(&cfg)),
        "SplitSnapshot" => Some(decl_with_docs::<SplitSnapshot>(&cfg)),
        "SplitCreated" => Some(decl_with_docs::<fresh_core::api::SplitCreated>(&cfg)),
        "SplitWindowOptions" => Some(decl_with_docs::<fresh_core::api::SplitWindowOptions>(&cfg)),
        "SplitAxis" => Some(decl_with_docs::<fresh_core::api::SplitAxis>(&cfg)),
        "SplitPlacement" => Some(decl_with_docs::<fresh_core::api::SplitPlacement>(&cfg)),
        "LineTarget" => Some(decl_with_docs::<fresh_core::api::LineTarget>(&cfg)),
        "PaneDescription" => Some(decl_with_docs::<fresh_core::api::PaneDescription>(&cfg)),
        "WorkspaceDescription" => Some(decl_with_docs::<fresh_core::api::WorkspaceDescription>(&cfg)),
        "ActionSpec" => Some(decl_with_docs::<ActionSpec>(&cfg)),
        "BufferSavedDiff" => Some(decl_with_docs::<BufferSavedDiff>(&cfg)),
        "LineDiffHunk" => Some(decl_with_docs::<LineDiffHunk>(&cfg)),
        "DiffBaselineResult" => Some(decl_with_docs::<DiffBaselineResult>(&cfg)),
        "CompareSide" => Some(decl_with_docs::<CompareSide>(&cfg)),
        "CompareHunk" => Some(decl_with_docs::<CompareHunk>(&cfg)),
        "CompareResult" => Some(decl_with_docs::<CompareResult>(&cfg)),
        "LayoutHints" => Some(decl_with_docs::<LayoutHints>(&cfg)),

        // Process types
        "SpawnResult" => Some(decl_with_docs::<SpawnResult>(&cfg)),
        "TypesetStyle" => Some(decl_with_docs::<fresh_core::typeset::TypesetStyle>(&cfg)),
        "TypesetSpan" => Some(decl_with_docs::<fresh_core::typeset::TypesetSpan>(&cfg)),
        "TypesetParagraph" => Some(decl_with_docs::<fresh_core::typeset::TypesetParagraph>(&cfg)),
        "TypesetMeasureRequest" => Some(decl_with_docs::<fresh_core::typeset::TypesetMeasureRequest>(&cfg)),
        "TypesetRun" => Some(decl_with_docs::<fresh_core::typeset::TypesetRun>(&cfg)),
        "TypesetSegment" => Some(decl_with_docs::<fresh_core::typeset::TypesetSegment>(&cfg)),
        "TypesetMeasuredParagraph" => Some(decl_with_docs::<fresh_core::typeset::TypesetMeasuredParagraph>(&cfg)),
        "TypesetFont" => Some(decl_with_docs::<fresh_core::typeset::TypesetFont>(&cfg)),
        "TypesetImageSize" => Some(decl_with_docs::<fresh_core::typeset::TypesetImageSize>(&cfg)),
        "TypesetMeasureResult" => Some(decl_with_docs::<fresh_core::typeset::TypesetMeasureResult>(&cfg)),
        "TypesetItem" => Some(decl_with_docs::<fresh_core::typeset::TypesetItem>(&cfg)),
        "TypesetPage" => Some(decl_with_docs::<fresh_core::typeset::TypesetPage>(&cfg)),
        "TypesetOutlineEntry" => Some(decl_with_docs::<fresh_core::typeset::TypesetOutlineEntry>(&cfg)),
        "TypesetPreview" => Some(decl_with_docs::<fresh_core::typeset::TypesetPreview>(&cfg)),
        "TypesetRenderRequest" => Some(decl_with_docs::<fresh_core::typeset::TypesetRenderRequest>(&cfg)),
        "TypesetRenderResult" => Some(decl_with_docs::<fresh_core::typeset::TypesetRenderResult>(&cfg)),
        "TypesetFamily" => Some(decl_with_docs::<fresh_core::typeset::TypesetFamily>(&cfg)),
        "TypesetFontList" => Some(decl_with_docs::<fresh_core::typeset::TypesetFontList>(&cfg)),
        "BackgroundProcessResult" => Some(decl_with_docs::<BackgroundProcessResult>(&cfg)),

        // Grep/Replace types
        "GrepMatch" => Some(decl_with_docs::<GrepMatch>(&cfg)),
        "ReplaceResult" => Some(decl_with_docs::<ReplaceResult>(&cfg)),
        "SearchTakeResult" => Some(decl_with_docs::<SearchTakeResult>(&cfg)),
        // SearchHandle is the JS-side wrapper over a numeric handle id.
        // The Rust type can't be exported (non-serializable runtime state).
        "SearchHandle" => Some(
            "interface SearchHandle { searchId: number; take(): SearchTakeResult; cancel(): void; }".to_string(),
        ),

        // Terminal types
        "TerminalResult" => Some(decl_with_docs::<TerminalResult>(&cfg)),
        "TerminalScreen" => Some(decl_with_docs::<TerminalScreen>(&cfg)),
        "CreateTerminalOptions" => Some(decl_with_docs::<CreateTerminalOptions>(&cfg)),
        "CreateWindowWithTerminalOptions" => {
            Some(decl_with_docs::<fresh_core::api::CreateWindowWithTerminalOptions>(&cfg))
        }
        "SessionWithTerminalResult" => {
            Some(decl_with_docs::<fresh_core::api::SessionWithTerminalResult>(&cfg))
        }
        "CreatePreparingWindowOptions" => {
            Some(decl_with_docs::<fresh_core::api::CreatePreparingWindowOptions>(&cfg))
        }
        "PreparingWindowResult" => Some(decl_with_docs::<fresh_core::api::PreparingWindowResult>(&cfg)),

        // Composite buffer types (ts-rs renames these with Ts prefix)
        "TsCompositeLayoutConfig" | "CompositeLayoutConfig" => {
            Some(decl_with_docs::<CompositeLayoutConfig>(&cfg))
        }
        "TsCompositeSourceConfig" | "CompositeSourceConfig" => {
            Some(decl_with_docs::<CompositeSourceConfig>(&cfg))
        }
        "TsCompositePaneStyle" | "CompositePaneStyle" => Some(decl_with_docs::<CompositePaneStyle>(&cfg)),
        "TsCompositeHunk" | "CompositeHunk" => Some(decl_with_docs::<CompositeHunk>(&cfg)),
        "TsSyntaxRegion" | "SyntaxRegion" => Some(decl_with_docs::<fresh_core::api::SyntaxRegion>(&cfg)),
        "TsCreateCompositeBufferOptions" | "CreateCompositeBufferOptions" => {
            Some(decl_with_docs::<CreateCompositeBufferOptions>(&cfg))
        }

        // View transform types
        "ViewTokenWireKind" => Some(decl_with_docs::<ViewTokenWireKind>(&cfg)),
        "TokenColor" => Some(decl_with_docs::<TokenColor>(&cfg)),
        "ViewTokenStyle" => Some(decl_with_docs::<ViewTokenStyle>(&cfg)),
        "ViewTokenWire" => Some(decl_with_docs::<ViewTokenWire>(&cfg)),
        "VirtualLineTextOverlay" => Some(decl_with_docs::<fresh_core::api::VirtualLineTextOverlay>(&cfg)),

        // Document structure (addDocumentLine)
        "DocumentLineKind" => Some(decl_with_docs::<fresh_core::api::DocumentLineKind>(&cfg)),
        "DocumentTableRow" => Some(decl_with_docs::<fresh_core::api::DocumentTableRow>(&cfg)),
        "DocumentAlign" => Some(decl_with_docs::<fresh_core::api::DocumentAlign>(&cfg)),
        "DocumentRange" => Some(decl_with_docs::<fresh_core::api::DocumentRange>(&cfg)),
        "DocumentMarkup" => Some(decl_with_docs::<fresh_core::api::DocumentMarkup>(&cfg)),
        "DocumentDrawing" => Some(decl_with_docs::<fresh_core::api::DocumentDrawing>(&cfg)),
        "DocumentDrawingRow" => Some(decl_with_docs::<fresh_core::api::DocumentDrawingRow>(&cfg)),
        "DocumentLine" => Some(decl_with_docs::<fresh_core::api::DocumentLine>(&cfg)),

        // UI types (ts-rs renames these with Ts prefix)
        "TsActionPopupAction" | "ActionPopupAction" => Some(decl_with_docs::<ActionPopupAction>(&cfg)),
        "ActionPopupOptions" => Some(decl_with_docs::<ActionPopupOptions>(&cfg)),
        "ConfirmButton" => Some(decl_with_docs::<ConfirmButton>(&cfg)),
        "ConfirmOptions" => Some(decl_with_docs::<ConfirmOptions>(&cfg)),
        "AddMenuItemOptions" => Some(decl_with_docs::<fresh_core::api::AddMenuItemOptions>(&cfg)),
        "FileExplorerMenuItemOptions" => Some(decl_with_docs::<fresh_core::api::FileExplorerMenuItemOptions>(&cfg)),
        "FileExplorerMenuScope" => Some(decl_with_docs::<fresh_core::api::FileExplorerMenuScope>(&cfg)),
        "FileExplorerEntryKind" => Some(decl_with_docs::<fresh_core::api::FileExplorerEntryKind>(&cfg)),
        "FileExplorerMenuTarget" => Some(decl_with_docs::<fresh_core::api::FileExplorerMenuTarget>(&cfg)),
        "TabMenuItemOptions" => Some(decl_with_docs::<fresh_core::api::TabMenuItemOptions>(&cfg)),
        "TabMenuScope" => Some(decl_with_docs::<fresh_core::api::TabMenuScope>(&cfg)),
        "TabMenuTarget" => Some(decl_with_docs::<fresh_core::api::TabMenuTarget>(&cfg)),
        "OpenInSystemAppResult" => Some(decl_with_docs::<fresh_core::api::OpenInSystemAppResult>(&cfg)),
        "TsLspMenuItem" | "LspMenuItem" => Some(decl_with_docs::<fresh_core::api::LspMenuItem>(&cfg)),
        "TsHighlightSpan" => Some(decl_with_docs::<TsHighlightSpan>(&cfg)),
        "FileExplorerDecoration" => Some(decl_with_docs::<FileExplorerDecoration>(&cfg)),
        "FileExplorerSlotEntry" => Some(decl_with_docs::<FileExplorerSlotEntry>(&cfg)),
        "FileExplorerLeadingSlot" => Some(decl_with_docs::<FileExplorerLeadingSlot>(&cfg)),
        "FileExplorerTrailingSlot" => Some(decl_with_docs::<FileExplorerTrailingSlot>(&cfg)),
        "FileExplorerTooltip" => Some(decl_with_docs::<FileExplorerTooltip>(&cfg)),

        // Virtual buffer option types
        "TextPropertyEntry" | "JsTextPropertyEntry" => Some(decl_with_docs::<JsTextPropertyEntry>(&cfg)),
        "CreateVirtualBufferOptions" => Some(decl_with_docs::<CreateVirtualBufferOptions>(&cfg)),
        "CreateVirtualBufferInSplitOptions" => Some(decl_with_docs::<CreateVirtualBufferInSplitOptions>(&cfg)),
        "CreateVirtualBufferInExistingSplitOptions" => {
            Some(decl_with_docs::<CreateVirtualBufferInExistingSplitOptions>(&cfg))
        }

        // Return types
        "TextPropertiesAtCursor" => Some(decl_with_docs::<TextPropertiesAtCursor>(&cfg)),
        "VirtualBufferResult" => Some(decl_with_docs::<VirtualBufferResult>(&cfg)),
        "BufferGroupResult" => Some(decl_with_docs::<BufferGroupResult>(&cfg)),
        "BufferGroupTitleSegment" => Some(decl_with_docs::<BufferGroupTitleSegment>(&cfg)),

        // Prompt and directory types
        "PromptSuggestion" | "Suggestion" => Some(decl_with_docs::<Suggestion>(&cfg)),
        "DirEntry" => Some(decl_with_docs::<DirEntry>(&cfg)),

        // Diagnostic types
        "JsDiagnostic" => Some(decl_with_docs::<JsDiagnostic>(&cfg)),
        "JsRange" => Some(decl_with_docs::<JsRange>(&cfg)),
        "JsPosition" => Some(decl_with_docs::<JsPosition>(&cfg)),

        // Grammar info types
        "GrammarInfoSnapshot" => Some(decl_with_docs::<GrammarInfoSnapshot>(&cfg)),

        // Language pack types
        "LanguagePackConfig" => Some(decl_with_docs::<LanguagePackConfig>(&cfg)),
        "LspServerPackConfig" => Some(decl_with_docs::<LspServerPackConfig>(&cfg)),
        "ProcessLimitsPackConfig" => Some(decl_with_docs::<ProcessLimitsPackConfig>(&cfg)),
        "FormatterPackConfig" => Some(decl_with_docs::<FormatterPackConfig>(&cfg)),

        // Edit rule types
        "EditRuleSet" => Some(decl_with_docs::<EditRuleSet>(&cfg)),
        "EditRule" => Some(decl_with_docs::<EditRule>(&cfg)),
        "EditRuleTrigger" => Some(decl_with_docs::<EditRuleTrigger>(&cfg)),

        // Overlay/inline styling types
        "OverlayOptions" => Some(decl_with_docs::<OverlayOptions>(&cfg)),
        "OverlayColorSpec" => Some(decl_with_docs::<OverlayColorSpec>(&cfg)),
        "ScrollbarMarker" => Some(decl_with_docs::<ScrollbarMarker>(&cfg)),
        "InlineOverlay" => Some(decl_with_docs::<InlineOverlay>(&cfg)),
        "OffsetUnit" => Some(decl_with_docs::<fresh_core::text_property::OffsetUnit>(&cfg)),
        "StyledSegment" => Some(decl_with_docs::<fresh_core::text_property::StyledSegment>(&cfg)),
        "StyledText" => Some(decl_with_docs::<fresh_core::api::StyledText>(&cfg)),

        // Widget library types — declarative plugin UI.
        // See docs/internal/plugin-widget-library-design.md.
        "WidgetSpec" => Some(decl_with_docs::<fresh_core::api::WidgetSpec>(&cfg)),
        "WidgetPanelOptions" => Some(decl_with_docs::<fresh_core::api::WidgetPanelOptions>(&cfg)),
        "ScrollAlign" => Some(decl_with_docs::<fresh_core::api::ScrollAlign>(&cfg)),
        "HintEntry" => Some(decl_with_docs::<fresh_core::api::HintEntry>(&cfg)),
        "ButtonKind" => Some(decl_with_docs::<fresh_core::api::ButtonKind>(&cfg)),
        "LabelAlign" => Some(decl_with_docs::<fresh_core::api::LabelAlign>(&cfg)),
        "Elide" => Some(decl_with_docs::<fresh_core::api::Elide>(&cfg)),
        "LabelRole" => Some(decl_with_docs::<fresh_core::api::LabelRole>(&cfg)),
        "WidgetAction" => Some(decl_with_docs::<fresh_core::api::WidgetAction>(&cfg)),
        "WidgetMutation" => Some(decl_with_docs::<fresh_core::api::WidgetMutation>(&cfg)),
        "TreeNode" => Some(decl_with_docs::<fresh_core::api::TreeNode>(&cfg)),
        "TableCell" => Some(decl_with_docs::<fresh_core::api::TableCell>(&cfg)),
        "TabEntry" => Some(decl_with_docs::<fresh_core::api::TabEntry>(&cfg)),
        "CompletionItem" => Some(decl_with_docs::<fresh_core::api::CompletionItem>(&cfg)),
        "DualListOption" => Some(decl_with_docs::<fresh_core::api::DualListOption>(&cfg)),
        "TableColumn" => Some(decl_with_docs::<fresh_core::api::TableColumn>(&cfg)),
        "BoardCard" => Some(decl_with_docs::<fresh_core::api::BoardCard>(&cfg)),
        "BoardColumn" => Some(decl_with_docs::<fresh_core::api::BoardColumn>(&cfg)),
        "TextWindowAnchor" => Some(decl_with_docs::<fresh_core::api::TextWindowAnchor>(&cfg)),

        // Authority — payload schema for `editor.setAuthority(...)`.
        // Hand-written because the authoritative struct lives in
        // `fresh-editor` and this crate must not depend on it
        // (principle 3: core is opaque to backend kinds). Keep this in
        // sync with `crates/fresh-editor/src/services/authority/mod.rs`.
        "AuthorityPayload" => Some(AUTHORITY_PAYLOAD_DECL.to_string()),

        // Remote-agent attach spec for `editor.attachRemoteAgent(...)`.
        // Hand-written for the same reason as `AuthorityPayload`: the
        // authoritative `RemoteAgentSpec` struct lives in `fresh-editor`.
        // Keep in sync with
        // `crates/fresh-editor/src/services/authority/mod.rs`.
        "RemoteAgentSpec" => Some(REMOTE_AGENT_SPEC_DECL.to_string()),

        // Remote Indicator override — payload for
        // `editor.setRemoteIndicatorState(...)`. Same hand-written
        // rationale: the authoritative enum lives in
        // `fresh-editor::view::ui::status_bar::RemoteIndicatorOverride`
        // and this crate must not depend on it. Keep in sync.
        "RemoteIndicatorStatePayload" => Some(REMOTE_INDICATOR_STATE_DECL.to_string()),

        // Typed plugin paths. A bare `string` (an authority path on the active
        // window) stays valid everywhere for backward compatibility; these two
        // tag a path for a specific filesystem. Hand-written because the
        // authoritative `PluginPath` enum is decoded in the backend, not
        // ts-rs-derived. Keep in sync with `fresh_core::api::PluginPath` and
        // `editor.localPath` / `editor.windowPath`.
        "LocalPath" => Some(LOCAL_PATH_DECL.to_string()),
        "WindowPath" => Some(WINDOW_PATH_DECL.to_string()),
        "AuthorityPath" => Some(AUTHORITY_PATH_DECL.to_string()),

        _ => None,
    }
}

/// A path that always resolves on the local editor host. Built via
/// `editor.localPath(...)`.
const LOCAL_PATH_DECL: &str = r#"type LocalPath = { kind: "local"; value: string };"#;

/// A path that resolves on a specific window's authority filesystem. Built via
/// `editor.windowPath(windowId, ...)`.
const WINDOW_PATH_DECL: &str =
    r#"type WindowPath = { kind: "authority"; window: WindowId; value: string };"#;

/// A path that resolves on the active window's authority filesystem, stated
/// explicitly. Built via `editor.authorityPath(...)`.
const AUTHORITY_PATH_DECL: &str = r#"type AuthorityPath = { kind: "authority"; value: string };"#;

/// Hand-written declaration for `AuthorityPayload` and its helpers.
/// See the doc comment on the match arm for why this isn't ts-rs.
///
/// Emitted as plain `type …` (not `export type …`) to match the rest of
/// the file — the generated d.ts lives in global scope and plugins
/// reference types by bare name without importing them.
const AUTHORITY_PAYLOAD_DECL: &str = r#"type AuthorityFilesystem = { kind: "local" };

type AuthoritySpawner =
  | { kind: "local" }
  | {
      kind: "docker-exec";
      container_id: string;
      user?: string | null;
      workspace?: string | null;
      env?: [string, string][];
    };

type AuthorityTerminalWrapper =
  | { kind: "host-shell" }
  | {
      kind: "explicit";
      command: string;
      args: string[];
      manages_cwd?: boolean;
    };

type AuthorityPayload = {
  filesystem: AuthorityFilesystem;
  spawner: AuthoritySpawner;
  terminal_wrapper: AuthorityTerminalWrapper;
  display_label?: string;
  /**
  * What a terminal's tab calls where this authority's shells run, shorter
  * than `display_label` (a dev container's `name`). Omitted: the label.
  */
  place_name?: string;
  /**
  * Optional host↔remote workspace path mapping. The dev-container
  * authority sets both roots (editor.getCwd() on host;
  * remoteWorkspaceFolder on container) so LSP URIs translate at the
  * host/container boundary. Local and SSH authorities omit it.
  */
  path_translation?: PathTranslationSpec;
};
type PathTranslationSpec = {
  host_root: string;
  remote_root: string;
};"#;

/// Hand-written declaration for `RemoteAgentSpec` (the
/// `editor.attachRemoteAgent(...)` payload), covering both transports
/// (`kubectl-exec` and `ssh`) and the window-mode fields. Keep in sync with
/// `crates/fresh-editor/src/services/authority/mod.rs`'s `RemoteAgentSpec` /
/// `RemoteTransportSpec` — this crate must not depend on `fresh-editor`, so the
/// shape is mirrored by hand.
const REMOTE_AGENT_SPEC_DECL: &str = r#"type RemoteAgentTransport = {
  kind: "kubectl-exec";
  /** kubeconfig context to select (`--context`); omit for the current one. */
  context?: string | null;
  namespace: string;
  pod: string;
  /** Target container in a multi-container pod (`-c`). */
  container?: string | null;
  /** Pod-side workspace root the terminal opens in. */
  workspace?: string | null;
} | {
  kind: "ssh";
  /** Login user. Optional — omit for `host` / `ssh://host`, letting ssh pick
  * the user from its own config or the current local user. */
  user?: string | null;
  host: string;
  port?: number | null;
  identity_file?: string | null;
  /** Remote directory to root the session at. */
  remote_path?: string | null;
  /** Extra `ssh` arguments (e.g. `-J jump`, `-o ProxyCommand=…`) applied to
  * every ssh invocation for this session. */
  extra_args?: string[];
};

type RemoteAgentSpec = {
  transport: RemoteAgentTransport;
  /**
  * Captured in-pod env (PATH/HOME/LANG/…) applied to LSP spawns and
  * binary-presence probes. Omit when no probe was run.
  */
  base_env?: [string, string][];
  /**
  * When true, attach as a NEW window (born-attached, coexisting with the
  * existing windows) rather than re-pointing the window showing the current
  * project. The Orchestrator sets this so a cloud session is a real session
  * row beside local ones.
  */
  window?: boolean;
  /** Window label (window mode only). Omit to use the transport's display. */
  label?: string;
  /** Optional agent argv for the new window's seed terminal (window mode). */
  command?: string[];
  /**
   * Grow this *preparing* window (from `createPreparingWindow`) into the
   * session instead of minting a new one — window mode only. The
   * Orchestrator opens a placeholder the user lands in while the connect
   * runs, so a remote workspace is somewhere to be from the moment it is
   * asked for, and a connect that fails reports on that page rather than
   * only in the dock. Ignored if the window is gone by the time the connect
   * lands.
   */
  adopt_window?: WindowId;
};"#;

/// Hand-written declaration for `RemoteIndicatorStatePayload`. Keep in
/// sync with
/// `crates/fresh-editor/src/view/ui/status_bar.rs::RemoteIndicatorOverride`
/// (the struct this crate must not depend on).
const REMOTE_INDICATOR_STATE_DECL: &str = r#"type RemoteIndicatorStatePayload =
  | { kind: "local" }
  | { kind: "connecting"; label?: string | null }
  | { kind: "connected"; label?: string | null }
  | { kind: "failed_attach"; error?: string | null }
  | { kind: "disconnected"; label?: string | null };"#;

/// Types that are dependencies of other types and must always be included.
/// These are types referenced inside option structs or other complex types
/// that aren't directly in method signatures.
const DEPENDENCY_TYPES: &[&str] = &[
    "TypesetStyle",                    // typesetMeasure / typesetRender
    "TypesetSpan",                     // typesetMeasure / typesetRender
    "TypesetParagraph",                // typesetMeasure / typesetRender
    "TypesetMeasureRequest",           // typesetMeasure / typesetRender
    "TypesetRun",                      // typesetMeasure / typesetRender
    "TypesetSegment",                  // typesetMeasure / typesetRender
    "TypesetMeasuredParagraph",        // typesetMeasure / typesetRender
    "TypesetFont",                     // typesetMeasure / typesetRender
    "TypesetImageSize",                // typesetMeasure / typesetRender
    "TypesetMeasureResult",            // typesetMeasure / typesetRender
    "TypesetItem",                     // typesetMeasure / typesetRender
    "TypesetPage",                     // typesetMeasure / typesetRender
    "TypesetOutlineEntry",             // typesetMeasure / typesetRender
    "TypesetPreview",                  // typesetMeasure / typesetRender
    "TypesetRenderRequest",            // typesetMeasure / typesetRender
    "TypesetRenderResult",             // typesetMeasure / typesetRender
    "TypesetFamily",                   // typesetFonts
    "TypesetFontList",                 // typesetFonts
    "WindowId",                        // A window's (and its workspace's) id, everywhere
    "TextPropertyEntry",               // Used in CreateVirtualBuffer*Options.entries
    "TsCompositeLayoutConfig",         // Used in createCompositeBuffer opts
    "TsCompositeSourceConfig",         // Used in createCompositeBuffer opts.sources
    "TsCompositePaneStyle",            // Used in TsCompositeSourceConfig.style
    "TsCompositeHunk",                 // Used in createCompositeBuffer opts.hunks
    "CompareSide",                     // Used in CompareHunk (compareBuffers)
    "CompareHunk",                     // Used in CompareResult.hunks
    "TsSyntaxRegion",                  // Used by setSyntaxRegions
    "TsCreateCompositeBufferOptions",  // Options for createCompositeBuffer
    "ViewportInfo",                    // Used by plugins for viewport queries
    "ScreenSize",                      // Used by editor.getScreenSize()
    "RenderedRow",                     // RenderedPane.rows (editor.getRenderedRows())
    "RenderedCell",                    // RenderedRow.cells
    "ReleaseNotes",                    // Used by editor.releaseNotes()
    "KeyEventPayload",                 // Used by editor.getNextKey()
    "SplitSnapshot",                   // Used by editor.listSplits()
    "SplitCreated",                    // Resolved by editor.splitWindow()
    "SplitWindowOptions",              // Options for editor.splitWindow()
    "SplitAxis",                       // SplitWindowOptions.direction
    "SplitPlacement",                  // SplitWindowOptions.place
    "LineTarget",                      // Used by editor.setLineTargets()
    "PaneDescription",                 // Part of WorkspaceDescription
    "WorkspaceDescription",            // Returned by editor.describeWorkspace()
    "LayoutHints",                     // Used by plugins for view transforms
    "ViewTokenWire",                   // Used by plugins for view transforms
    "ViewTokenWireKind",               // Used by ViewTokenWire
    "TokenColor",                      // Used by ViewTokenStyle fg/bg
    "ViewTokenStyle",                  // Used by ViewTokenWire
    "PromptSuggestion",                // Used by plugins for prompt suggestions
    "DirEntry",                        // Used by plugins for directory entries
    "BufferInfo",                      // Used by listBuffers, getBufferInfo
    "WindowInfo",                      // Used by listWindows
    "RemoteBackendInfo",               // Used by WindowInfo.remote
    "JsDiagnostic",                    // Used by getAllDiagnostics
    "JsRange",                         // Used by JsDiagnostic
    "JsPosition",                      // Used by JsRange
    "ActionSpec",                      // Used by executeActions
    "TsActionPopupAction",             // Used by ActionPopupOptions.actions
    "ActionPopupOptions",              // Used by showActionPopup
    "ConfirmButton",                   // Used by ConfirmOptions.buttons
    "ConfirmOptions",                  // Used by showConfirm
    "AddMenuItemOptions",              // Used by addMenuItem
    "FileExplorerMenuItemOptions",     // Used by addFileExplorerMenuItem
    "FileExplorerMenuScope",           // Used by FileExplorerMenuItemOptions
    "FileExplorerEntryKind",           // Used by FileExplorerMenuTarget
    "FileExplorerMenuTarget",          // Passed to a file explorer menu item's handler
    "TabMenuItemOptions",              // Used by addTabMenuItem
    "TabMenuScope",                    // Used by TabMenuItemOptions
    "TabMenuTarget",                   // Passed to a tab menu item's handler
    "OpenInSystemAppResult",           // Returned by openInSystemApp
    "TsLspMenuItem",                   // Used by setLspMenuContributions
    "FileExplorerDecoration",          // Used by setFileExplorerDecorations
    "FileExplorerSlotEntry",           // Used by setFileExplorerSlots
    "FileExplorerLeadingSlot",         // Used by FileExplorerSlotEntry
    "FileExplorerTrailingSlot",        // Used by FileExplorerSlotEntry
    "FileExplorerTooltip",             // Used by FileExplorerTrailingSlot
    "FormatterPackConfig",             // Used by LanguagePackConfig.formatter
    "EditRule",                        // Used by EditRuleSet.rules
    "EditRuleTrigger",                 // Used by EditRule.on
    "ProcessLimitsPackConfig",         // Used by LspServerPackConfig.process_limits
    "TerminalResult",                  // Used by createTerminal return type
    "TerminalScreen",                  // Used by getTerminalScreens return type
    "CreateWindowWithTerminalOptions", // Used by createWindowWithTerminal opts
    "SessionWithTerminalResult",       // Used by createWindowWithTerminal return type
    "CreatePreparingWindowOptions",    // Used by createPreparingWindow opts
    "PreparingWindowResult",           // Used by createPreparingWindow return type
    "CreateTerminalOptions",           // Used by createTerminal opts parameter
    "CursorInfo",                      // Used by getPrimaryCursor, getAllCursors
    "OverlayOptions",                  // Used by TextPropertyEntry.style and InlineOverlay
    "OverlayColorSpec",                // Used by OverlayOptions.fg/bg
    "InlineOverlay",                   // Used by TextPropertyEntry.inlineOverlays
    "OffsetUnit",                      // Used by InlineOverlay.unit
    "StyledSegment",                   // Used by TextPropertyEntry.segments
    "GrammarInfoSnapshot",             // Used by listGrammars
    "DocumentLineKind",                // Used by DocumentLine.kind
    "DocumentTableRow",                // Used by DocumentLine.row
    "DocumentAlign",                   // Used by DocumentLine.align
    "DocumentRange",                   // Used by DocumentLine.cells
    "DocumentMarkup",                  // Used by DocumentLine.markup
    "DocumentDrawing",                 // Used by DocumentLine.drawing and .report
    "DocumentDrawingRow",              // Used by DocumentDrawing.rows
    "AnimationRect",                   // Used by animateArea
    "PluginAnimationEdge",             // Used by PluginAnimationKind
    "PluginAnimationKind",             // Used by animateArea/animateVirtualBuffer
    // Widget library types (see docs/internal/plugin-widget-library-design.md)
    "HintEntry",          // Used by WidgetSpec::HintBar
    "ButtonKind",         // Used by WidgetSpec::Button.intent
    "LabelAlign",         // Used by mountFloatingWidget's labelAlign option
    "Elide",              // Used by WidgetSpec::Label.elide
    "LabelRole",          // Used by WidgetSpec::Label.role
    "TreeNode",           // Used by WidgetSpec::Tree.nodes
    "TableCell",          // Used by TreeNode.cells
    "TabEntry",           // Used by WidgetSpec::Tabs.tabs
    "CompletionItem",     // Used by WidgetSpec::Text.completions, WidgetMutation
    "DualListOption",     // Used by WidgetSpec::DualList
    "TableColumn",        // Used by WidgetSpec::Table
    "BoardColumn",        // Used by WidgetSpec::Board.columns
    "BoardCard",          // Used by BoardColumn.cards
    "TextWindowAnchor",   // Used by TreeNode::windowAnchor
    "WidgetSpec",         // Used by mountWidgetPanel/updateWidgetPanel
    "WidgetPanelOptions", // Used by mountWidgetPanel
    "ScrollAlign",        // Used by scrollToWidget
    "WidgetAction",       // Used by widgetCommand
    "WidgetMutation",     // Used by widgetMutate
    // Streaming-search pull handle (referenced via ts_raw on beginSearch)
    "SearchTakeResult",
    "SearchHandle",
    // Replace result (referenced via ts_raw on replaceInFile)
    "ReplaceResult",
    // What createBufferGroup resolves to (declared in the hand-written
    // EditorAPI tail, which the reference scan does not read)
    "BufferGroupResult",
];

/// Collect TypeScript type declarations based on referenced types from proc macro
///
/// Uses `JSEDITORAPI_REFERENCED_TYPES` to determine which types to include.
/// Also includes dependency types that are referenced by other types.
pub fn collect_ts_types() -> String {
    use crate::backend::quickjs_backend::JSEDITORAPI_REFERENCED_TYPES;

    let mut types = Vec::new();
    // Track by declaration content to prevent duplicates from aliases
    // (e.g., "CompositeHunk" and "TsCompositeHunk" both resolve to the same decl)
    let mut included_decls = std::collections::HashSet::new();

    // First, include dependency types (order matters - dependencies first)
    for type_name in DEPENDENCY_TYPES {
        if let Some(decl) = get_type_decl(type_name) {
            if included_decls.insert(decl.clone()) {
                types.push(decl);
            }
        }
    }

    // Collect types referenced by the API
    for type_name in JSEDITORAPI_REFERENCED_TYPES {
        // Declared from the config schema in write_fresh_dts instead.
        if *type_name == crate::config_types::CONFIG_TYPE {
            continue;
        }
        if let Some(decl) = get_type_decl(type_name) {
            if included_decls.insert(decl.clone()) {
                types.push(decl);
            }
        } else {
            // Log warning for unknown types (these need to be added to get_type_decl)
            eprintln!(
                "Warning: Type '{}' is referenced in API but not registered in get_type_decl()",
                type_name
            );
        }
    }

    types.join("\n\n")
}

/// Validate TypeScript syntax using oxc parser
///
/// Returns Ok(()) if the syntax is valid, or an error with the parse errors.
pub fn validate_typescript(source: &str) -> Result<(), String> {
    let allocator = Allocator::default();
    let source_type = SourceType::d_ts();

    let parser_ret = Parser::new(&allocator, source, source_type).parse();

    if parser_ret.errors.is_empty() {
        Ok(())
    } else {
        let errors: Vec<String> = parser_ret
            .errors
            .iter()
            .map(|e: &oxc_diagnostics::OxcDiagnostic| e.to_string())
            .collect();
        Err(format!("TypeScript parse errors:\n{}", errors.join("\n")))
    }
}

/// Format TypeScript source code using oxc codegen
///
/// Parses the TypeScript and regenerates it with consistent formatting.
/// Returns the original source if parsing fails.
pub fn format_typescript(source: &str) -> String {
    let allocator = Allocator::default();
    let source_type = SourceType::d_ts();

    let parser_ret = Parser::new(&allocator, source, source_type).parse();

    if !parser_ret.errors.is_empty() {
        // Return original source if parsing fails
        return source.to_string();
    }

    // Generate formatted code from AST
    Codegen::new().build(&parser_ret.program).code
}

/// API reference sections for the `EditorAPI` methods declared in
/// `plugin_api_trailer` below. They bypass the proc macro, so they can't
/// carry `#[plugin_api(section = "...")]`. Overloads of macro methods
/// (`getPluginApi`, `on`, `off`) take their section from the macro.
const TRAILER_SECTIONS: &[(&str, &str)] = &[
    ("openMachine", "Machines"),
    ("walkTree", "Machines"),
    ("readFilePrefixes", "Machines"),
    ("runOnTarget", "Machines"),
    ("machineEnv", "Machines"),
    ("defineConfigEnum", "Config"),
    ("getPluginConfig", "Config"),
    ("createBufferGroup", "Buffer Groups"),
    ("readFileAsync", "Files"),
    ("readFileBase64Async", "Files"),
    ("fileExistsAsync", "Files"),
    ("fileStatAsync", "Files"),
    ("readDirAsync", "Files"),
    ("writeFileAsync", "Files"),
    ("replaceFileAsync", "Files"),
    ("replaceFileBase64Async", "Files"),
    ("createDirAsync", "Files"),
    ("getEnvAsync", "Environment"),
    ("scratchCreateAsync", "Plugin Storage"),
    ("scratchDiscardAsync", "Plugin Storage"),
];

/// Generate and write the complete fresh.d.ts file, and the API
/// reference pages under `docs/plugins/api/` that are rendered from it.
///
/// Combines ts-rs generated types with proc macro output,
/// validates the syntax, formats the output, and writes to disk.
pub fn write_fresh_dts() -> Result<(), String> {
    use crate::backend::quickjs_backend::{JSEDITORAPI_TS_EDITOR_API, JSEDITORAPI_TS_PREAMBLE};

    let ts_types = collect_ts_types();

    // After the macro-generated EditorAPI interface, merge in a
    // typed overload of `getPluginApi` that looks through the
    // `FreshPluginRegistry` interface (declared in the preamble,
    // augmented by each loaded plugin's `plugins.d.ts`). Declared
    // AFTER the base interface so TypeScript's overload resolution
    // prefers the typed form when the name is a known key; the
    // untyped `getPluginApi(name: string): unknown | null` from the
    // macro output is the fallback.
    let plugin_api_trailer = r#"

/** A machine opened with `editor.openMachine`. Closed on `close()` or plugin unload. */
interface FreshMachine {
  id: number;
  /** "linux" | "macos" | "windows" | "other", as the machine reports. */
  platform: string;
  home: string;
  /** The authority's own label, empty for a plain local one. */
  label: string;
  walkTree(root: string, options?: WalkTreeOptions): Promise<WalkTreeResult>;
  readFilePrefixes(requests: { path: string; maxBytes: number }[]): Promise<FilePrefix[]>;
  /** Run a command here, without a shell. `stdoutTo` streams stdout into
   *  that file instead (`stdout` then resolves empty; this computer only).
   *  Never rejects: a command that could not be started, or a machine that
   *  is closed or whose window has closed, resolves with `code` -1 and the
   *  reason in `stderr`. `kill()` stops it here, on an SSH host or in a
   *  Kubernetes pod; in a container it runs to completion. */
  run(program: string, args?: string[], cwd?: string, stdoutTo?: string): ProcessHandle<CommandResult>;
  /** Environment variables, for the names that are set. A remote machine is
   *  asked with `printenv`; never this computer's values for another machine. */
  env(names: string[]): Promise<Record<string, string>>;
  /** Idempotent: closing twice is not an error. */
  close(): Promise<boolean>;
}

interface WalkTreeOptions {
  /** Directory basenames skipped at every depth. */
  skipDirs?: string[];
  includeHidden?: boolean;
  includeDirs?: boolean;
  /** Depth below the root; 1 is a direct child. Omitted means unbounded. */
  maxDepth?: number;
  maxEntries?: number;
}

interface WalkTreeEntry {
  path: string;
  /** Path relative to the walk root, "/"-separated on every platform. */
  rel: string;
  kind: "file" | "dir" | "symlink";
  /** Unix timestamp. */
  mtime: number;
  size: number;
}

interface WalkTreeResult {
  entries: WalkTreeEntry[];
  /** True when `maxEntries` stopped the walk early. */
  truncated: boolean;
}

/** One result from `readFilePrefixes`: `text` on success, else `error`. */
interface FilePrefix {
  path: string;
  text?: string;
  error?: string;
}

/** A non-zero `code` resolves rather than rejecting. */
interface CommandResult {
  code: number;
  stdout: string;
  stderr: string;
}

/** Bare shapes bound to machine 0, the active window's own authority. */
interface EditorAPI {
  /** Open a machine to read without attaching it to a window.
   *  `{ kind: "window", window?: WindowId }` borrows a window's own authority
   *  (the active window's when `window` is omitted): `run` on it runs where
   *  that window's files are, whichever window is active.
   *  `{ kind: "ssh" | "kubectl-exec", ... }` connects to a machine nothing is
   *  attached to; it is read-only, so `run` resolves with `code` -1. Anything else is an
   *  `AuthorityPayload`, as `setAuthority` takes. */
  openMachine(
    spec:
      | { kind: "window"; window?: WindowId }
      | RemoteAgentTransport
      | AuthorityPayload,
  ): Promise<FreshMachine>;
  walkTree(root: string, options?: WalkTreeOptions): Promise<WalkTreeResult>;
  readFilePrefixes(requests: { path: string; maxBytes: number }[]): Promise<FilePrefix[]>;
  /** Run a command on the active window's machine, without a shell: a remote
   *  window runs it there, unlike `spawnHostProcess`. For another window, use
   *  `run` on the machine `openMachine({ kind: "window", window })` returns.
   *  `stdoutTo` streams stdout into that file instead (`stdout` then resolves
   *  empty). Resolves with a non-zero `code` rather than rejecting, and with
   *  `code` -1 (the reason in `stderr`) when the command could not be
   *  started; `kill()` stops it, as `run` says. The replacement for
   *  `spawnProcess`. */
  runOnTarget(program: string, args?: string[], cwd?: string, stdoutTo?: string): ProcessHandle<CommandResult>;
  machineEnv(names: string[]): Promise<Record<string, string>>;
}

/**
 * Typed overload of `editor.getPluginApi`. When the caller passes a
 * key that some loaded plugin declared in `FreshPluginRegistry`, the
 * return type is narrowed to that plugin's API. Unknown names fall
 * through to the untyped `unknown | null` signature.
 */
interface EditorAPI {
  getPluginApi<K extends keyof FreshPluginRegistry>(name: K): FreshPluginRegistry[K] | null;
}

/**
 * Typed overload of `editor.defineConfigEnum`. The macro-generated
 * signature can't express `<E extends string>` propagating from the
 * `values` array into the return type, so it's declared here. Use
 * `as const` on the `values` array to get a literal-union return:
 *
 * ```ts
 * const mode = editor.defineConfigEnum("mode", {
 *   values: ["normal", "insert"] as const,
 *   default: "normal",
 * });
 * mode; // typed as "normal" | "insert"
 * ```
 *
 * Typed overload of `editor.getPluginConfig`. Plugins that declared
 * their fields via `defineConfigX` can pass the shape type explicitly:
 * `editor.getPluginConfig<{ autoEnable: boolean; ... }>()`. Without
 * the generic, falls back to `unknown`.
 */
interface EditorAPI {
  defineConfigEnum<E extends string>(
    name: string,
    options: { values: readonly E[]; default: NoInfer<E>; description?: string },
  ): E;
  getPluginConfig<T = unknown>(): T;
}

/**
 * Maps every hook event name to its payload type.
 *
 * Payloads match the flat JSON produced by `hook_args_to_json` on the Rust
 * side (`HookArgs` is `#[serde(untagged)]`, so each variant serializes as its
 * fields only). The TypeScript types here are derived directly from the Rust
 * field definitions and must be kept in sync with `fresh-core/src/hooks.rs`.
 *
 * `action` in `pre_command`/`post_command` is the serde JSON of the `Action`
 * enum: unit variants serialize as a plain string (e.g. `"MoveLeft"`),
 * tuple variants as a single-key object (e.g. `{"InsertChar": "a"}`).
 */
interface HookEventMap {
  // ── lifecycle ────────────────────────────────────────────────────────────
  editor_initialized: Record<string, never>;
  plugins_loaded: Record<string, never>;
  ready: Record<string, never>;
  focus_gained: Record<string, never>;
  /**
   * Whether pictures are drawn in pixels (`editor.terminalDrawsPixels()`)
   * changed: the terminal answered how it draws images, the session's client
   * in use changed, or `terminal.graphics` was changed. Read the new value
   * with `editor.terminalDrawsPixels()`.
   */
  terminal_graphics_changed: Record<string, never>;
  authority_changed: { label: string };
  trust_changed: { level: "trusted" | "restricted" | "blocked" };
  /**
   * The effective config changed — the user saved from the Settings UI,
   * or the config was reloaded from disk. Payload-free by design:
   * re-read what you care about with `editor.getPluginConfig()` /
   * `editor.getConfig()`, both of which already reflect the new values
   * when the handler runs.
   *
   * Any plugin that caches a `defineConfigX` value (rather than reading
   * it at point of use) should subscribe, or its setting will appear to
   * do nothing until the editor restarts. Does not fire for the
   * plugin's own `editor.setSetting(...)` writes.
   */
  config_changed: Record<string, never>;
  /**
   * The editor-wide input mode (`editor.setInputMode`) changed — vi, or
   * another modal-editing plugin, was turned on or off or switched between
   * its sub-modes. `mode` is the new value (`null` when cleared). A plugin
   * whose window-scoped editor mode should step aside while an input mode
   * is on re-checks here, since a window's editor mode outranks it.
   */
  input_mode_changed: { mode: string | null };

  // ── buffer lifecycle ─────────────────────────────────────────────────────
  buffer_activated: { buffer_id: number; window_id: WindowId };
  buffer_deactivated: { buffer_id: number; window_id: WindowId };
  buffer_closed: { buffer_id: number; window_id: WindowId };
  /**
   * A buffer group closed: its plugin closed it, the user closed its tab,
   * or a buffer one of its panels named by `bufferId` was closed. Group
   * ids are per window, so match on `window_id` as well as `group_id`.
   */
  buffer_group_closed: { group_id: number; window_id: WindowId };

  // ── file I/O ─────────────────────────────────────────────────────────────
  before_file_open: { path: string };
  after_file_open: { path: string; buffer_id: number; window_id: WindowId };
  before_file_save: { path: string; buffer_id: number; window_id: WindowId };
  after_file_save: { path: string; buffer_id: number; window_id: WindowId };
  /**
   * Fired after a buffer is reloaded from disk: auto-revert picked up an
   * external change (e.g. `git checkout <ref> -- <file>` in another
   * terminal), or the user ran an explicit revert. Reloads don't fire
   * `after_file_save`, so plugins that surface disk-derived state
   * (git gutter, etc.) should subscribe to this too or their decorations
   * go stale on every external reset.
   */
  after_file_revert: { path: string; buffer_id: number };
  /**
   * Fired by the file explorer after a paste/duplicate/etc. mutates
   * the filesystem without going through a buffer save. Plugins that
   * surface FS-derived state (git status badges, etc.) should
   * subscribe in addition to `after_file_save` to refresh on
   * explorer-driven changes too.
   */
  after_file_explorer_change: { path: string };

  // ── text edits ───────────────────────────────────────────────────────────
  before_insert: { buffer_id: number; window_id: WindowId; position: number; text: string };
  after_insert: {
    buffer_id: number;
    window_id: WindowId;
    position: number;
    text: string;
    affected_start: number;
    affected_end: number;
    start_line: number;
    end_line: number;
    lines_added: number;
  };
  before_delete: { buffer_id: number; window_id: WindowId; start: number; end: number };
  after_delete: {
    buffer_id: number;
    window_id: WindowId;
    start: number;
    end: number;
    deleted_text: string;
    affected_start: number;
    deleted_len: number;
    start_line: number;
    end_line: number;
    lines_removed: number;
  };
  /**
   * Fired after any edit changes a buffer's content, whoever made it —
   * typing, a bulk edit (multi-cursor typing, a replace, the undo or redo of
   * either) that fires no `after_insert` / `after_delete`, an LSP code action
   * or rename, your own `insertText` / `replaceRange` / `replaceInBuffer`,
   * the on-save formatter.
   *
   * Carries no positions: it says the buffer changed, so re-read it. It is
   * coalesced — a buffer edited several times before the editor next looks is
   * reported once — so treat it as "something changed" and never as a count
   * of edits.
   *
   * Your own edits are included, so a handler that edits the buffer it was
   * told about is called again. Guard it with a flag of your own.
   */
  buffer_modified: { buffer_id: number; window_id: WindowId };

  // ── cursor & viewport ────────────────────────────────────────────────────
  cursor_moved: {
    buffer_id: number;
    window_id: WindowId;
    cursor_id: number;
    old_position: number;
    new_position: number;
    line: number;
    text_properties: Record<string, unknown>[];
  };
  viewport_changed: {
    split_id: number;
    buffer_id: number;
    window_id: WindowId;
    top_byte: number;
    top_line: number | null;
    width: number;
    height: number;
  };

  // ── rendering ────────────────────────────────────────────────────────────
  render_start: { buffer_id: number };
  render_line: {
    buffer_id: number;
    line_number: number;
    byte_start: number;
    byte_end: number;
    content: string;
  };
  lines_changed: {
    buffer_id: number;
    lines: {
      line_number: number;
      byte_start: number;
      byte_end: number;
      content: string;
      /** This line's role in an embedded-language region — a Markdown fenced
       * code block, a Vue `<script>`/`<style>` block — as the highlighting
       * engine classifies it while parsing. `"open"` and `"close"` are the
       * delimiter lines; `"body"` is content strictly inside.
       *
       * Absent for ordinary lines AND when the region state could not be
       * resolved (a >1MiB buffer whose viewport has no parse checkpoint before
       * it yet). Treat absence as *unknown*, never as "outside a region": the
       * point of this field is that a bare ``` opens or closes depending on
       * every fence above it, so there is nothing to fall back on. */
      region?: "open" | "body" | "close";
      /** Where this line sits in a table the buffer's grammar recognizes.
       * `role` is the line's kind (`"header"` is the column-name row,
       * `"delimiter"` the `|---|---|` row, `"row"` a data row); `first_row`
       * marks the data row directly below the delimiter; `last` marks the
       * table's final line.
       *
       * Companion to `region`, and recoverable where that is not: "is this a
       * table row" *is* derivable from a line's own text, so a consumer may
       * fall back to its own rule when this is absent. What it cannot derive
       * is where the table starts and ends — that needs the neighbouring
       * lines, and an edit-sized batch does not contain them.
       *
       * `last` is false rather than unknown when the engine could not see the
       * line below the table, so a consumer drawing a closing edge from it
       * draws none instead of one in the wrong place. */
      table?: {
        role: "header" | "delimiter" | "row";
        first_row: boolean;
        last: boolean;
      };
      /** This line's place in a block that runs over several lines: a Typst
       * formula (`kind: "math"`, `$ … $`) or a call whose arguments do, or a
       * code block (`kind: "code"`, `#figure(` … `)`, `#{` … `}`). `role` is
       * `"open"` where the block starts, `"close"` where it ends, `"body"` in
       * between; a block that opens and closes on one line gives that line
       * none, and a line where one ends and the next starts (`) #g(`) is the
       * new one's `"open"`. Where blocks nest, the outermost is reported: a
       * content block among a call's arguments (`caption: [ … ]`) is part of
       * the call, while content trailing it (`#align(center)[ … ]`) is no
       * block.
       *
       * Like `region`, absent both for ordinary lines and when the state could
       * not be resolved: treat absence as *unknown*. */
      block?: {
        kind: "math" | "code";
        role: "open" | "body" | "close";
      };
    }[];
    /** Buffer version these byte ranges were captured at. Pass back to
     * coordinate-mapping APIs to repair stale offsets from this batch. */
    epoch: number;
    /** Whether any split shows this buffer in compose/preview mode, read from
     * the live view states as this batch was built.
     *
     * Gate decoration work on this, not on
     * `getBufferInfo(buffer_id).is_composing_in_any_split`. The editor marks
     * these lines as seen the moment it sends the batch, so the batch is the
     * only offer they get, while `getBufferInfo` reads the editor's cached
     * state, which the editor refreshes on its own schedule — early in a mode
     * change it still reports the mode the buffer just left. Gating on
     * `getBufferInfo` therefore drops the first decoration pass at random, leaving the
     * document undecorated until an edit or a scroll produces another
     * batch. */
    is_composing_in_any_split: boolean;
    /** The text width of the pane composing this buffer (the narrowest, when
     * more than one does), or null when none does. Read from the same live
     * state as the batch, so a layout measured from it fits the pane it is
     * drawn in. `getViewport()` is the focused pane's, which with the source
     * and its rendered view side by side is the source. */
    composing_pane_width: number | null;
  };

  // ── commands ─────────────────────────────────────────────────────────────
  pre_command: { action: string | Record<string, unknown> };
  post_command: { action: string | Record<string, unknown> };
  /**
   * NOT EMITTED. Declared here historically, but nothing in the editor ever
   * fires it: `editor.on("idle", ...)` registers successfully and the handler
   * is never called. Listed so that its absence is documented rather than
   * discovered — do not build on it. For "run something later", drive it from
   * an event that does fire (`cursor_moved`, `buffer_changed`) or from your
   * own `spawnProcess` timer.
   */
  idle: { milliseconds: number };
  resize: { width: number; height: number };

  // ── prompts ──────────────────────────────────────────────────────────────
  /**
   * The text in a prompt opened with `editor.startPrompt` changed. Fires on
   * every keystroke, so a plugin can refilter its suggestions.
   */
  prompt_changed: { prompt_type: string; input: string };
  /**
   * The user pressed Enter in a prompt opened with `editor.startPrompt`.
   * `input` is the chosen suggestion's `value`, or the typed text when no
   * suggestion is chosen.
   */
  prompt_confirmed: { prompt_type: string; input: string; selected_index: number | null };
  /** The user pressed Esc in a prompt opened with `editor.startPrompt`. */
  prompt_cancelled: { prompt_type: string; input: string };
  /** The highlighted suggestion in a prompt changed. */
  prompt_selection_changed: { prompt_type: string; selected_index: number };

  // ── mouse ────────────────────────────────────────────────────────────────
  mouse_click: MouseClickHookArgs;
  mouse_move: { column: number; row: number; content_x: number; content_y: number };
  mouse_scroll: { buffer_id: number; delta: number; col: number; row: number };

  // ── LSP ──────────────────────────────────────────────────────────────────
  diagnostics_updated: { uri: string; count: number };
  lsp_references: {
    symbol: string;
    locations: { file: string; line: number; column: number }[];
  };
  lsp_implementation: {
    symbol: string;
    locations: { file: string; line: number; column: number }[];
  };
  /**
   * A language server sent a request (server to client) with a method the
   * editor does not handle itself. `params` is a JSON string, or `null`.
   * The editor answers the server with `null`.
   */
  lsp_server_request: {
    language: string;
    method: string;
    server_command: string;
    params: string | null;
  };
  /**
   * A server -> client notification whose method the editor does not handle
   * itself (e.g. clangd's `textDocument/clangd.fileStatus`, `$/memoryUsage`).
   * Unlike `lsp_server_request`, `params` is the parsed JSON value, not a
   * string. `server_name` tells apart several servers for one language.
   *
   * ```ts
   * editor.on("lsp/custom_notification", (e) => {
   *   if (e.method === "textDocument/clangd.fileStatus" && e.params) {
   *     editor.setStatus(`clangd: ${(e.params as { status: string }).status}`);
   *   }
   * });
   * ```
   */
  "lsp/custom_notification": {
    language: string;
    server_name: string;
    method: string;
    /** JSON-RPC params: an object or array, or `null` when omitted */
    params: Record<string, unknown> | unknown[] | null;
  };
  lsp_server_error: {
    language: string;
    server_command: string;
    error_type: string;
    message: string;
  };
  lsp_status_clicked: {
    language: string;
    has_error: boolean;
    missing_servers: string[];
    user_dismissed: boolean;
  };
  /**
   * An LSP navigation resolved to a URI whose scheme this plugin claimed
   * with `registerLspUriScheme`. `line` and `character` are 0-indexed, as
   * the server sent them.
   */
  lsp_open_external_uri: {
    uri: string;
    scheme: string;
    line: number;
    character: number;
    language: string;
    server_name: string;
  };

  // ── UI events ────────────────────────────────────────────────────────────
  /** The user chose an action in a popup opened with `editor.showActionPopup`. */
  action_popup_result: { popup_id: string; action_id: string };
  /** The user answered a dialog opened with `editor.showConfirm`:
   *  `button_id` is the chosen button's id (Esc chooses the last one), or
   *  `""` when the dialog went away unanswered. */
  confirm_result: { id: string; button_id: string };
  /**
   * User clicked a plugin-registered status-bar token. Subscribers
   * filter by `plugin_name` + `token_name`. Use this to re-open a
   * deferred prompt or surface the relevant settings UI for whatever
   * the token represents (e.g. trust chip → trust-elevation popup).
   */
  status_bar_token_clicked: { plugin_name: string; token_name: string };
  process_output: { process_id: number; data: string };
  language_changed: { buffer_id: number; language: string };
  theme_inspect_key: { theme_name: string; key: string };
  keyboard_shortcuts: { bindings: { key: string; action: string }[] };

  // ── terminals ────────────────────────────────────────────────────────────
  // Payloads match crates/fresh-core/src/hooks.rs.
  /**
   * A terminal produced output. Fires on every read from the terminal, so
   * in-place redraws and progress bars count, not only new lines.
   * `window_id` is the window that owns the terminal, so a plugin can tell
   * which session the output belongs to.
   */
  terminal_output: {
    terminal_id: number;
    window_id: WindowId;
    last_line: string;
    /** The terminal's tab title; empty until it has a meaningful one. */
    terminal_title: string;
    /** The last OSC 133 / OSC 9;4 activity marker: `true` while a command
     *  runs, `false` once it has finished, `null` if the program never
     *  emitted one. */
    osc_activity: boolean | null;
  };
  /** A terminal's process exited. `exit_code` is `null` when a signal ended it. */
  terminal_exit: { terminal_id: number; window_id: WindowId; exit_code: number | null };

  // ── file watching ────────────────────────────────────────────────────────
  /** A path watched with `editor.watchPath` changed. */
  path_changed: {
    handle: number;
    path: string;
    /** "modify" | "create" | "delete" | "rename" | "other" */
    kind: string;
  };

  // ── windows ──────────────────────────────────────────────────────────────
  // A window is what the Orchestrator shows as a session. See
  // docs/internal/orchestrator-sessions-design.md.
  /**
   * A window (an Orchestrator session) was created, by `editor.createWindow`
   * or when sessions are restored at startup.
   */
  window_created: { id: WindowId; label: string; root: string };
  /** A window was closed. */
  window_closed: { id: WindowId };
  /**
   * What the workspace server told its clients (see `workspaceServer`):
   * a workspace added, changed or removed, the dock's folders. Its kind is
   * `event.ev`.
   */
  workspace_server_event: { event: { ev: string; [key: string]: unknown } };
  /**
   * The user typed into a window's content: a key that reached one of its
   * buffers or its terminal, not the chrome around them. Switching to a
   * window does not fire it. At most once per window per half-minute.
   */
  window_interaction: { window_id: WindowId };
  /** The active window changed, once the switch has finished. */
  active_window_changed: { previous_id: WindowId | null; active_id: WindowId };
  /**
   * What the user is looking at changed: the active buffer of the active
   * window is a different `(window, buffer)` than before. The one hook to
   * subscribe to for "the active buffer" — it fires for a tab switch, a
   * split focus, an open, a window dive and a workspace restore alike,
   * after `active_window_changed` / `buffer_activated` for the same change.
   * `reason` is `"window"` (a window switch), `"buffer"` (a different
   * buffer in the same window) or `"open"` (the same buffer re-pointed at
   * another file in place).
   */
  active_buffer_changed: {
    window_id: WindowId;
    buffer_id: number;
    previous: { window_id: WindowId; buffer_id: number } | null;
    reason: string;
  };
  /**
   * Which chrome region holds the keyboard changed: `"editor"` (a pane),
   * `"explorer"` (the file tree), `"dock"`, or `"section"` (a sidebar
   * section, named by `plugin` and `panel_id`). Fires once per change, so
   * a plugin can answer "does the pane have the keyboard?" without
   * inferring it from its own focus events.
   */
  chrome_focus_changed: {
    window_id: WindowId;
    region: string;
    plugin: string | null;
    panel_id: number | null;
  };

  // ── widget runtime ───────────────────────────────────────────────────────
  /**
   * A widget mounted via `editor.mountWidgetPanel` emitted a
   * semantic event. Fired when the host's hit-test routes a mouse
   * click to a `Toggle` / `Button` widget node within a mounted
   * widget panel. See `docs/internal/plugin-widget-library-design.md`.
   *
   * Panel ids are plugin-local: the host keys panels by
   * (plugin, id) and delivers each event only to the plugin that
   * owns the panel, so ids never need to be globally unique.
   * Routing is by `panel_id` (matches the id the plugin allocated
   * at mount time) plus `widget_key` (the stable `key` set on the
   * widget spec node, or empty when the spec did not assign one).
   *
   * `event_type` and `payload` shapes:
   *   * Text field: `event_type = "change"`, `payload = { value, cursorByte }`.
   *   * Toggle: `event_type = "toggle"`, `payload = { checked: <new> }`.
   *   * Button: `event_type = "activate"`, `payload = {}`.
   *   * Esc, a click outside, or the `[×]` of a closable panel:
   *     `event_type = "cancel"`. The host has already unmounted the panel.
   */
  widget_event: {
    window_id: WindowId;
    panel_id: number;
    widget_key: string;
    event_type: string;
    payload: Record<string, unknown>;
    /** The widget that holds the panel's focus now, after the event
     *  (`""` for none) — the host's fact; see `getPanelFocusKey`. */
    focus_key: string;
  };
}

/**
 * Typed overloads of `editor.on` / `editor.off`.
 *
 * When the event name is a key of `HookEventMap` the handler receives a
 * fully-typed payload — TypeScript will flag misspelled field accesses at
 * compile time. Unknown event names fall through to the untyped base
 * signatures in the EditorAPI interface.
 *
 * Both function-value and handler-name forms are supported:
 *
 * ```ts
 * editor.on("buffer_activated", (args) => { /* args.buffer_id is number *\/ });
 * editor.on("buffer_activated", "myHandler");   // registerHandler("myHandler", fn)
 * ```
 */
interface EditorAPI {
  on<K extends keyof HookEventMap>(
    eventName: K,
    handler: (args: HookEventMap[K]) => boolean | void | Promise<boolean | void>,
  ): void;
  on<K extends keyof HookEventMap>(eventName: K, handlerName: string): void;
  off<K extends keyof HookEventMap>(
    eventName: K,
    handler: (args: HookEventMap[K]) => boolean | void | Promise<boolean | void>,
  ): void;
  off<K extends keyof HookEventMap>(eventName: K, handlerName: string): void;
  /**
   * Create a buffer group: multiple panels appearing as one tab.
   *
   * `layout` is a JSON string. A leaf is `{type: "scrollable", id}` or
   * `{type: "fixed", id, height}`; `{type: "split", direction: "h" | "v",
   * ratio, first, second}` arranges two of them, `"h"` side by side. A
   * fixed leaf that shows a widget panel is as tall as its panel, wherever
   * it is drawn: a row that wraps where the pane is narrow takes the lines it
   * wraps onto. `height`, in the terminal's rows, is where it starts.
   *
   * A leaf gets a new read-only panel buffer, which the group owns and
   * closes with itself. A leaf with `bufferId` shows that existing buffer
   * instead (a file the user has open, say), and it stays an ordinary
   * buffer: editable, in its tabs, and left open when the group closes.
   * Each panel has its own view of it, so two panels can show one file in
   * different view modes. Closing the buffer closes the group.
   *
   * A scrollable leaf with `path` shows that file: the buffer that has it
   * open, as for `bufferId`, or else one the group opens without a tab.
   * Such a buffer is an ordinary file buffer otherwise (the quit prompt and
   * hot exit cover it); closing the group closes it if it has no unsaved
   * changes, and gives it a tab in the group's pane if it has.
   *
   * The result names each panel's buffer (`panels`) and split
   * (`panelSplits`, for `createScrollSyncGroup`, `setLineWrap` and
   * `setLayoutHints`). Group ids are per window.
   *
   * `options.inTabOf` names the buffer whose tab the pane is on: the
   * group is shown in that tab, instead of in a tab of its own. The tab
   * stays the file's tab in every way (its name, its unsaved mark, closing
   * it, its place in the tab bar); only what it shows changes. The group
   * lives as long as the tab does, and when it closes the tab shows the
   * file again. For any other buffer, the group gets a tab of its own.
   */
  createBufferGroup(
    name: string,
    mode: string,
    layout: unknown,
    options?: { inTabOf?: number },
  ): Promise<BufferGroupResult>;
}
/**
 * The async forms of the file calls. They answer what the sync call
 * answers, as a promise (a failure: rejected). The web client can only
 * answer later, as its files are the workspace server's, so these read the
 * same in both clients; the sync forms are deprecated. (Declared here: the
 * runtime makes them from the sync calls, `ASYNC_FILE_CALLS` in
 * quickjs_backend.rs.)
 */
interface EditorAPI {
  /** `readFile`, answered as a promise: the form to call, as the web client
   * answers it so too (its files are the workspace server's). */
  readFileAsync(path: string | LocalPath | WindowPath | AuthorityPath): Promise<string | null>;
  /** `readFileBase64`, answered as a promise: the form to call, as the web client
   * answers it so too (its files are the workspace server's). */
  readFileBase64Async(path: string | LocalPath | WindowPath | AuthorityPath): Promise<string | null>;
  /** `fileExists`, answered as a promise: the form to call, as the web client
   * answers it so too (its files are the workspace server's). */
  fileExistsAsync(path: string | LocalPath | WindowPath | AuthorityPath): Promise<boolean>;
  /** `fileStat`, answered as a promise: the form to call, as the web client
   * answers it so too (its files are the workspace server's). Its answer:
   * `null` when there is no such path. */
  fileStatAsync(path: string | LocalPath | WindowPath | AuthorityPath): Promise<{
    isFile: boolean;
    isDir: boolean;
    size: number;
    readonly: boolean;
  } | null>;
  /** `readDir`, answered as a promise: the form to call, as the web client
   * answers it so too (its files are the workspace server's). */
  readDirAsync(path: string | LocalPath | WindowPath | AuthorityPath): Promise<DirEntry[]>;
  /** `writeFile`, answered as a promise: the form to call, as the web client
   * answers it so too (its files are the workspace server's). */
  writeFileAsync(path: string | LocalPath | WindowPath | AuthorityPath, content: string): Promise<boolean>;
  /** `replaceFile`, answered as a promise: the form to call, as the web client
   * answers it so too (its files are the workspace server's). */
  replaceFileAsync(path: string | LocalPath | WindowPath | AuthorityPath, content: string): Promise<boolean>;
  /** `replaceFileBase64`, answered as a promise: the form to call, as the web client
   * answers it so too (its files are the workspace server's). */
  replaceFileBase64Async(path: string | LocalPath | WindowPath | AuthorityPath, base64: string): Promise<boolean>;
  /** `createDir`, answered as a promise: the form to call, as the web client
   * answers it so too (its files are the workspace server's). */
  createDirAsync(path: string | LocalPath | WindowPath | AuthorityPath): Promise<boolean>;
  /** `getEnv`, answered as a promise: the form to call, as the web client
   * answers it so too (its environment is the workspace server's, where its programs run). */
  getEnvAsync(name: string): Promise<string | null>;
  /** `scratchCreate`, answered as a promise: the form to call, as the web client
   * answers it so too (its staging folders are the workspace server's). */
  scratchCreateAsync(label: string): Promise<string | null>;
  /** `scratchDiscard`, answered as a promise: the form to call, as the web client
   * answers it so too (its staging folders are the workspace server's). */
  scratchDiscardAsync(token: string): Promise<boolean>;
}
"#;

    let root = workspace_root();

    // The config's type comes from its JSON Schema (see config_types.rs).
    let schema_path = root.join("crates/fresh-editor/plugins/config-schema.json");
    let schema: serde_json::Value = serde_json::from_str(
        &std::fs::read_to_string(&schema_path)
            .map_err(|e| format!("{}: {}", schema_path.display(), e))?,
    )
    .map_err(|e| format!("{}: {}", schema_path.display(), e))?;
    let config_types = crate::config_types::schema_to_ts(&schema)?;

    let content = format!(
        "{}\n{}\n{}\n{}{}",
        JSEDITORAPI_TS_PREAMBLE,
        ts_types,
        config_types,
        JSEDITORAPI_TS_EDITOR_API,
        plugin_api_trailer
    );

    // Validate the generated TypeScript syntax
    validate_typescript(&content)?;

    // Format the TypeScript
    let formatted = format_typescript(&content);

    write_if_changed(
        &root.join("crates/fresh-editor/plugins/lib/fresh.d.ts"),
        &formatted,
    )?;

    for page in crate::api_docs::render(&formatted, &api_sections())? {
        write_if_changed(
            &root.join("docs/plugins/api").join(page.file),
            &page.content,
        )?;
    }

    Ok(())
}

/// Every `EditorAPI` method's API reference section.
fn api_sections() -> std::collections::HashMap<&'static str, &'static str> {
    use crate::backend::quickjs_backend::JSEDITORAPI_TS_SECTIONS;
    JSEDITORAPI_TS_SECTIONS
        .iter()
        .chain(TRAILER_SECTIONS)
        .copied()
        .collect()
}

fn workspace_root() -> std::path::PathBuf {
    let manifest_dir = std::env::var("CARGO_MANIFEST_DIR").unwrap_or_else(|_| ".".to_string());
    std::path::Path::new(&manifest_dir)
        .parent() // crates/
        .and_then(|p| p.parent()) // workspace root
        .map(std::path::Path::to_path_buf)
        .unwrap_or_else(|| std::path::PathBuf::from("."))
}

/// Write `content` to `path` unless it already holds exactly that.
fn write_if_changed(path: &std::path::Path, content: &str) -> Result<(), String> {
    if std::fs::read_to_string(path).ok().as_deref() == Some(content) {
        return Ok(());
    }
    if let Some(parent) = path.parent() {
        std::fs::create_dir_all(parent).map_err(|e| e.to_string())?;
    }
    std::fs::write(path, content).map_err(|e| format!("{}: {}", path.display(), e))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Generate, validate, format, and write fresh.d.ts
    /// Run with: cargo test -p fresh-plugin-runtime write_fresh_dts_file -- --ignored --nocapture
    #[test]
    #[ignore]
    fn write_fresh_dts_file() {
        // write_fresh_dts validates syntax and formats before writing
        write_fresh_dts().expect("Failed to write fresh.d.ts");
        println!("Successfully generated, validated, and formatted fresh.d.ts");
    }

    /// Type check all plugins using TypeScript compiler
    /// Skips if tsc is not available in PATH
    /// Run with: cargo test -p fresh-plugin-runtime type_check_plugins -- --ignored --nocapture
    #[test]
    #[ignore]
    fn type_check_plugins() {
        // Check if tsc is available
        let tsc_check = std::process::Command::new("tsc").arg("--version").output();

        match tsc_check {
            Ok(output) if output.status.success() => {
                println!(
                    "Found tsc: {}",
                    String::from_utf8_lossy(&output.stdout).trim()
                );
            }
            _ => {
                println!("tsc not found in PATH, skipping type check test");
                return;
            }
        }

        // Find the check-types.sh script
        let manifest_dir = std::env::var("CARGO_MANIFEST_DIR").unwrap_or_else(|_| ".".to_string());
        let script_path = std::path::Path::new(&manifest_dir)
            .parent()
            .and_then(|p| p.parent())
            .map(|p| p.join("crates/fresh-editor/plugins/check-types.sh"))
            .expect("Failed to find check-types.sh");

        println!("Running type check script: {}", script_path.display());

        // Run the check-types.sh script
        let output = std::process::Command::new("bash")
            .arg(&script_path)
            .output()
            .expect("Failed to run check-types.sh");

        let stdout = String::from_utf8_lossy(&output.stdout);
        let stderr = String::from_utf8_lossy(&output.stderr);

        println!("stdout:\n{}", stdout);
        if !stderr.is_empty() {
            println!("stderr:\n{}", stderr);
        }

        // The script outputs "X file(s) had type errors" if there are errors
        if stdout.contains("had type errors") || !output.status.success() {
            panic!(
                "TypeScript type check failed. Run 'crates/fresh-editor/plugins/check-types.sh' to see details."
            );
        }

        println!("All plugins type check successfully!");
    }

    // ========================================================================
    // Type declaration tests
    // ========================================================================

    #[test]
    fn test_get_type_decl_returns_all_expected_types() {
        let expected_types = vec![
            "BufferInfo",
            "WindowInfo",
            "RemoteBackendInfo",
            "CursorInfo",
            "ViewportInfo",
            "ScreenSize",
            "RenderedPane",
            "RenderedRow",
            "RenderedCell",
            "KeyEventPayload",
            "SplitSnapshot",
            "ActionSpec",
            "BufferSavedDiff",
            "LineDiffHunk",
            "DiffBaselineResult",
            "CompareSide",
            "CompareHunk",
            "CompareResult",
            "LayoutHints",
            "SpawnResult",
            "TypesetStyle",
            "TypesetSpan",
            "TypesetParagraph",
            "TypesetMeasureRequest",
            "TypesetRun",
            "TypesetSegment",
            "TypesetMeasuredParagraph",
            "TypesetFont",
            "TypesetImageSize",
            "TypesetMeasureResult",
            "TypesetItem",
            "TypesetPage",
            "TypesetOutlineEntry",
            "TypesetPreview",
            "TypesetRenderRequest",
            "TypesetRenderResult",
            "TypesetFamily",
            "TypesetFontList",
            "BackgroundProcessResult",
            "TerminalResult",
            "TerminalScreen",
            "CreateTerminalOptions",
            "CreateWindowWithTerminalOptions",
            "SessionWithTerminalResult",
            "CreatePreparingWindowOptions",
            "PreparingWindowResult",
            "TsCompositeLayoutConfig",
            "TsCompositeSourceConfig",
            "TsCompositePaneStyle",
            "TsCompositeHunk",
            "TsSyntaxRegion",
            "TsCreateCompositeBufferOptions",
            "ViewTokenWireKind",
            "TokenColor",
            "ViewTokenStyle",
            "ViewTokenWire",
            "VirtualLineTextOverlay",
            "DocumentLineKind",
            "DocumentTableRow",
            "DocumentAlign",
            "DocumentRange",
            "DocumentMarkup",
            "DocumentDrawing",
            "DocumentDrawingRow",
            "DocumentLine",
            "TsActionPopupAction",
            "ActionPopupOptions",
            "ConfirmButton",
            "ConfirmOptions",
            "TsHighlightSpan",
            "FileExplorerDecoration",
            "TextPropertyEntry",
            "CreateVirtualBufferOptions",
            "CreateVirtualBufferInSplitOptions",
            "CreateVirtualBufferInExistingSplitOptions",
            "TextPropertiesAtCursor",
            "VirtualBufferResult",
            "PromptSuggestion",
            "DirEntry",
            "JsDiagnostic",
            "JsRange",
            "JsPosition",
            "LanguagePackConfig",
            "LspServerPackConfig",
            "ProcessLimitsPackConfig",
            "FormatterPackConfig",
        ];

        for type_name in &expected_types {
            assert!(
                get_type_decl(type_name).is_some(),
                "get_type_decl should return a declaration for '{}'",
                type_name
            );
        }
    }

    #[test]
    fn test_get_type_decl_aliases_resolve_same() {
        // Rust name aliases should produce the same declaration as ts-rs name
        let alias_pairs = vec![
            ("CompositeHunk", "TsCompositeHunk"),
            ("SyntaxRegion", "TsSyntaxRegion"),
            ("CompositeLayoutConfig", "TsCompositeLayoutConfig"),
            ("CompositeSourceConfig", "TsCompositeSourceConfig"),
            ("CompositePaneStyle", "TsCompositePaneStyle"),
            (
                "CreateCompositeBufferOptions",
                "TsCreateCompositeBufferOptions",
            ),
            ("ActionPopupAction", "TsActionPopupAction"),
            ("Suggestion", "PromptSuggestion"),
            ("JsTextPropertyEntry", "TextPropertyEntry"),
        ];

        for (rust_name, ts_name) in &alias_pairs {
            let rust_decl = get_type_decl(rust_name);
            let ts_decl = get_type_decl(ts_name);
            assert!(
                rust_decl.is_some(),
                "get_type_decl should handle Rust name '{}'",
                rust_name
            );
            assert_eq!(
                rust_decl, ts_decl,
                "Alias '{}' and '{}' should produce identical declarations",
                rust_name, ts_name
            );
        }
    }

    #[test]
    fn test_terminal_types_exist() {
        let terminal_result = get_type_decl("TerminalResult");
        assert!(
            terminal_result.is_some(),
            "TerminalResult should be defined"
        );
        let decl = terminal_result.unwrap();
        assert!(
            decl.contains("bufferId"),
            "TerminalResult should have bufferId field"
        );
        assert!(
            decl.contains("terminalId"),
            "TerminalResult should have terminalId field"
        );
        assert!(
            decl.contains("splitId"),
            "TerminalResult should have splitId field"
        );

        let terminal_opts = get_type_decl("CreateTerminalOptions");
        assert!(
            terminal_opts.is_some(),
            "CreateTerminalOptions should be defined"
        );
    }

    #[test]
    fn test_cursor_info_type_exists() {
        let cursor_info = get_type_decl("CursorInfo");
        assert!(cursor_info.is_some(), "CursorInfo should be defined");
        let decl = cursor_info.unwrap();
        assert!(
            decl.contains("position"),
            "CursorInfo should have position field"
        );
        assert!(
            decl.contains("selection"),
            "CursorInfo should have selection field"
        );
    }

    #[test]
    fn test_collect_ts_types_no_duplicates() {
        let output = collect_ts_types();
        let lines: Vec<&str> = output.lines().collect();

        // Check for duplicate type/interface declarations
        let mut declarations = std::collections::HashSet::new();
        for line in &lines {
            let trimmed = line.trim();
            // Match type declarations: "type Foo = {" or "type Foo ="
            if trimmed.starts_with("type ") && trimmed.contains('=') {
                let name = trimmed
                    .strip_prefix("type ")
                    .unwrap()
                    .split(|c: char| c == '=' || c.is_whitespace())
                    .next()
                    .unwrap();
                assert!(
                    declarations.insert(name.to_string()),
                    "Duplicate type declaration found: '{}'",
                    name
                );
            }
        }
    }

    #[test]
    fn test_collect_ts_types_includes_dependency_types() {
        let output = collect_ts_types();
        let required_types = [
            "TextPropertyEntry",
            "TsCompositeLayoutConfig",
            "TsCompositeSourceConfig",
            "TsCompositePaneStyle",
            "TsCompositeHunk",
            "TsSyntaxRegion",
            "TsCreateCompositeBufferOptions",
            "PromptSuggestion",
            "BufferInfo",
            "CursorInfo",
            "TerminalResult",
            "CreateTerminalOptions",
        ];

        for type_name in &required_types {
            assert!(
                output.contains(type_name),
                "collect_ts_types output should contain type '{}'",
                type_name
            );
        }
    }

    #[test]
    fn test_generated_dts_validates_as_typescript() {
        use crate::backend::quickjs_backend::{JSEDITORAPI_TS_EDITOR_API, JSEDITORAPI_TS_PREAMBLE};

        let ts_types = collect_ts_types();
        let content = format!(
            "{}\n{}\n{}",
            JSEDITORAPI_TS_PREAMBLE, ts_types, JSEDITORAPI_TS_EDITOR_API
        );

        validate_typescript(&content).expect("Generated TypeScript should be syntactically valid");
    }

    #[test]
    fn test_generated_dts_no_undefined_type_references() {
        use crate::backend::quickjs_backend::{JSEDITORAPI_TS_EDITOR_API, JSEDITORAPI_TS_PREAMBLE};

        let ts_types = collect_ts_types();
        let content = format!(
            "{}\n{}\n{}",
            JSEDITORAPI_TS_PREAMBLE, ts_types, JSEDITORAPI_TS_EDITOR_API
        );

        // Collect all defined type names
        let mut defined_types = std::collections::HashSet::new();
        // Built-in types
        for builtin in &[
            "number",
            "string",
            "boolean",
            "void",
            "unknown",
            "null",
            "undefined",
            "Record",
            "Array",
            "Promise",
            "ProcessHandle",
            "PromiseLike",
            "BufferId",
            "SplitId",
            "EditorAPI",
            // Declared from the config schema in write_fresh_dts.
            crate::config_types::CONFIG_TYPE,
        ] {
            defined_types.insert(builtin.to_string());
        }

        // Extract defined types from declarations
        for line in content.lines() {
            let trimmed = line.trim();
            if trimmed.starts_with("type ") && trimmed.contains('=') {
                if let Some(name) = trimmed
                    .strip_prefix("type ")
                    .unwrap()
                    .split(|c: char| c == '=' || c.is_whitespace())
                    .next()
                {
                    defined_types.insert(name.to_string());
                }
            }
            if trimmed.starts_with("interface ") {
                if let Some(name) = trimmed
                    .strip_prefix("interface ")
                    .unwrap()
                    .split(|c: char| !c.is_alphanumeric() && c != '_')
                    .next()
                {
                    defined_types.insert(name.to_string());
                }
            }
        }

        // Extract capitalized identifiers from EditorAPI method signature lines only
        // (skip JSDoc comment lines which contain prose with capitalized words)
        let interface_section = JSEDITORAPI_TS_EDITOR_API;
        let mut undefined_refs = Vec::new();

        for line in interface_section.lines() {
            let trimmed = line.trim();

            // Skip JSDoc comments and blank lines
            if trimmed.starts_with('*')
                || trimmed.starts_with("/*")
                || trimmed.starts_with("//")
                || trimmed.is_empty()
                || trimmed == "{"
                || trimmed == "}"
            {
                continue;
            }

            // This should be a method signature line
            for word in trimmed.split(|c: char| !c.is_alphanumeric() && c != '_') {
                if word.is_empty() {
                    continue;
                }
                // Type references start with uppercase letter
                if word.chars().next().is_some_and(|c| c.is_uppercase())
                    && !defined_types.contains(word)
                {
                    undefined_refs.push(word.to_string());
                }
            }
        }

        // Remove duplicates for clearer error message
        undefined_refs.sort();
        undefined_refs.dedup();

        assert!(
            undefined_refs.is_empty(),
            "Found undefined type references in EditorAPI interface: {:?}",
            undefined_refs
        );
    }

    #[test]
    fn test_editor_api_cursor_methods_have_typed_returns() {
        use crate::backend::quickjs_backend::JSEDITORAPI_TS_EDITOR_API;

        let api = JSEDITORAPI_TS_EDITOR_API;

        // getPrimaryCursor should return CursorInfo | null, not unknown
        assert!(
            api.contains("getPrimaryCursor(): CursorInfo | null;"),
            "getPrimaryCursor should return CursorInfo | null, got: {}",
            api.lines()
                .find(|l| l.contains("getPrimaryCursor"))
                .unwrap_or("not found")
        );

        // getAllCursors should return CursorInfo[], not unknown
        assert!(
            api.contains("getAllCursors(): CursorInfo[];"),
            "getAllCursors should return CursorInfo[], got: {}",
            api.lines()
                .find(|l| l.contains("getAllCursors"))
                .unwrap_or("not found")
        );

        // getAllCursorPositions should return number[], not unknown
        assert!(
            api.contains("getAllCursorPositions(): number[];"),
            "getAllCursorPositions should return number[], got: {}",
            api.lines()
                .find(|l| l.contains("getAllCursorPositions"))
                .unwrap_or("not found")
        );
    }

    #[test]
    fn test_editor_api_terminal_methods_use_defined_types() {
        use crate::backend::quickjs_backend::JSEDITORAPI_TS_EDITOR_API;

        let api = JSEDITORAPI_TS_EDITOR_API;

        // createTerminal should use CreateTerminalOptions and TerminalResult
        assert!(
            api.contains("CreateTerminalOptions"),
            "createTerminal should reference CreateTerminalOptions"
        );
        assert!(
            api.contains("TerminalResult"),
            "createTerminal should reference TerminalResult"
        );
    }

    #[test]
    fn test_editor_api_composite_methods_use_ts_prefix_types() {
        use crate::backend::quickjs_backend::JSEDITORAPI_TS_EDITOR_API;

        let api = JSEDITORAPI_TS_EDITOR_API;

        // updateCompositeAlignment should use TsCompositeHunk (not CompositeHunk)
        assert!(
            api.contains("TsCompositeHunk[]"),
            "updateCompositeAlignment should use TsCompositeHunk[], not CompositeHunk[]"
        );

        // createCompositeBuffer should use TsCreateCompositeBufferOptions
        assert!(
            api.contains("TsCreateCompositeBufferOptions"),
            "createCompositeBuffer should use TsCreateCompositeBufferOptions"
        );
    }

    #[test]
    fn test_editor_api_prompt_suggestions_use_prompt_suggestion() {
        use crate::backend::quickjs_backend::JSEDITORAPI_TS_EDITOR_API;

        let api = JSEDITORAPI_TS_EDITOR_API;

        // setPromptSuggestions should use PromptSuggestion (not Suggestion)
        assert!(
            api.contains("PromptSuggestion[]"),
            "setPromptSuggestions should use PromptSuggestion[], not Suggestion[]"
        );
    }

    #[test]
    fn test_all_editor_api_methods_present() {
        use crate::backend::quickjs_backend::JSEDITORAPI_TS_EDITOR_API;

        let api = JSEDITORAPI_TS_EDITOR_API;

        // Comprehensive list of all expected methods
        let expected_methods = vec![
            "apiVersion",
            "getActiveBufferId",
            "getActiveSplitId",
            "listBuffers",
            "debug",
            "info",
            "warn",
            "error",
            "setStatus",
            "copyToClipboard",
            "setClipboard",
            "registerCommand",
            "unregisterCommand",
            "setContext",
            "executeAction",
            "cancelPrompt",
            "getCursorPosition",
            "getBufferPath",
            "getBufferLength",
            "isBufferModified",
            "saveBufferToPath",
            "getBufferInfo",
            "getPrimaryCursor",
            "getAllCursors",
            "getAllCursorPositions",
            "getViewport",
            "getScreenSize",
            "terminalDrawsPixels",
            "getCursorLine",
            "getLineStartPosition",
            "getLineEndPosition",
            "getBufferLineCount",
            "scrollToLineCenter",
            "findBufferByPath",
            "getBufferSavedDiff",
            "insertText",
            "deleteRange",
            "insertAtCursor",
            "openFile",
            "openFileInSplit",
            "showBuffer",
            "closeBuffer",
            "animateArea",
            "animateVirtualBuffer",
            "cancelAnimation",
            "on",
            "off",
            "getEnv",
            "getCwd",
            "pathJoin",
            "pathDirname",
            "pathBasename",
            "pathExtname",
            "pathIsAbsolute",
            "pathStorageKey",
            "utf8ByteLength",
            "computeLineDiff",
            "registerDiffBaseline",
            "diffAgainstBaseline",
            "diffBaselinePair",
            "getBaselineLines",
            "refreshDiffBaseline",
            "releaseDiffBaseline",
            "fileExists",
            "readFile",
            "readFileBase64",
            "writeFile",
            "replaceFile",
            "replaceFileBase64",
            "readDir",
            "createDir",
            // No `removePath` / `renamePath` / `copyPath`: a plugin cannot
            // name a path and have it removed or overwritten. What replaced
            // them names a staging directory, a package, or a state entry.
            "scratchCreate",
            "scratchPath",
            "scratchDiscard",
            "scratchFromDirectory",
            "installScratch",
            "uninstallPackage",
            "stateSet",
            "stateGet",
            "stateKeys",
            "stateDelete",
            "getTempDir",
            "getConfig",
            "getUserConfig",
            "getPluginConfig",
            "defineConfigBoolean",
            "defineConfigInteger",
            "defineConfigNumber",
            "defineConfigString",
            // `defineConfigEnum` is hand-written in the d.ts trailer
            // (generic <E> propagates `values` into the return), so it's
            // NOT in the macro-generated EditorAPI interface.
            "defineConfigStringArray",
            "defineConfigMap",
            "reloadConfig",
            "reloadThemes",
            "reloadAndApplyTheme",
            "registerGrammar",
            "registerLanguageConfig",
            "registerLspServer",
            "reloadGrammars",
            "getConfigDir",
            "getDataDir",
            "getHomeDir",
            "getWorkingDataDir",
            "getTerminalDir",
            "getThemesDir",
            "applyTheme",
            "getThemeSchema",
            "getBuiltinThemes",
            "getAllThemes",
            "getThemeData",
            "saveThemeFile",
            "themeFileExists",
            "deleteTheme",
            "fileStat",
            "isProcessRunning",
            "killProcess",
            "pluginTranslate",
            "createCompositeBuffer",
            "updateCompositeAlignment",
            "setSyntaxRegions",
            "closeCompositeBuffer",
            "flushLayout",
            "compositeNextHunk",
            "compositePrevHunk",
            "getHighlights",
            "getRenderedRows",
            "addOverlay",
            "clearNamespace",
            "clearAllOverlays",
            "clearOverlaysInRange",
            "clearOverlaysInRangeForNamespace",
            "removeOverlay",
            "addConceal",
            "clearConcealNamespace",
            "clearConcealsInRange",
            "charWidth",
            "stringWidth",
            "clearConcealsInRangeForNamespace",
            "addSoftBreak",
            "clearSoftBreakNamespace",
            "clearSoftBreaksInRange",
            "addDocumentLine",
            "clearDocumentLinesInRange",
            "clearDocumentLineNamespace",
            "setLayoutHints",
            "setFileExplorerDecorations",
            "clearFileExplorerDecorations",
            "setFileExplorerSlots",
            "clearFileExplorerSlots",
            "addVirtualText",
            "removeVirtualText",
            "removeVirtualTextsByPrefix",
            "clearVirtualTexts",
            "clearVirtualTextNamespace",
            "clearVirtualLinesInRange",
            "addVirtualLine",
            "prompt",
            "startPrompt",
            "startPromptWithInitial",
            "setPromptSuggestions",
            "setPromptSelectedIndex",
            "setPromptInputSync",
            "defineMode",
            "setEditorMode",
            "getEditorMode",
            "setInputMode",
            "getInputMode",
            "getPanelFocusKey",
            "closeSplit",
            "setSplitBuffer",
            "focusSplit",
            "setSplitScroll",
            "scrollToWidget",
            "setSplitRatio",
            "setSplitLabel",
            "clearSplitLabel",
            "getSplitByLabel",
            "distributeSplitsEvenly",
            "setBufferCursor",
            "setLineIndicator",
            "clearLineIndicators",
            "setLineNumbers",
            "setLineNumbersDefault",
            "setFoldIndicators",
            "setIndentationGuide",
            "setViewMode",
            "setViewState",
            "getViewState",
            "createMarker",
            "updateMarker",
            "deleteMarker",
            "queryMarkers",
            "getMarker",
            "setGlobalState",
            "getGlobalState",
            "setLineWrap",
            "createScrollSyncGroup",
            "setScrollSyncAnchors",
            "removeScrollSyncGroup",
            "executeActions",
            "showActionPopup",
            "setLspMenuContributions",
            "disableLspForLanguage",
            "setLspRootUri",
            "getAllDiagnostics",
            "getHandlers",
            "createVirtualBuffer",
            "createVirtualBufferInSplit",
            "createVirtualBufferInExistingSplit",
            "setVirtualBufferContent",
            "getTextPropertiesAtCursor",
            "spawnProcess",
            "spawnProcessWait",
            "spawnHostProcess",
            "httpFetch",
            "setAuthority",
            "clearAuthority",
            "setRemoteIndicatorState",
            "clearRemoteIndicatorState",
            "getBufferText",
            "delay",
            "sendLspRequest",
            "spawnBackgroundProcess",
            "killBackgroundProcess",
            "writeProcessStdin",
            "createTerminal",
            "getTerminalScreens",
            "sendTerminalInput",
            "closeTerminal",
            "signalWindow",
            "refreshLines",
            "getCurrentLocale",
            "loadPlugin",
            "unloadPlugin",
            "reloadPlugin",
            "listPlugins",
            "reloadInit",
            "runCommand",
            "listCommands",
            "mountFloatingWidget",
            "updateFloatingWidget",
            "unmountFloatingWidget",
            "floatingPanelControl",
            "setActiveWindowAnimated",
        ];

        let mut missing = Vec::new();
        for method in &expected_methods {
            // Check that the method name appears followed by ( in the API
            let pattern = format!("{}(", method);
            if !api.contains(&pattern) {
                missing.push(*method);
            }
        }

        assert!(
            missing.is_empty(),
            "Missing methods in EditorAPI interface: {:?}",
            missing
        );
    }

    /// Every call the runtime gives an `…Async` form is declared, and has
    /// an API reference section (one list, three places).
    #[test]
    fn every_async_file_call_is_declared() {
        use crate::backend::quickjs_backend::ASYNC_FILE_CALLS;
        let dts = std::fs::read_to_string(
            workspace_root().join("crates/fresh-editor/plugins/lib/fresh.d.ts"),
        )
        .expect("read fresh.d.ts");
        for name in ASYNC_FILE_CALLS {
            let async_name = format!("{name}Async");
            assert!(
                dts.contains(&format!("\t{async_name}(")),
                "{async_name} is not declared"
            );
            assert!(
                TRAILER_SECTIONS.iter().any(|(n, _)| *n == async_name),
                "{async_name} has no section"
            );
        }
    }
}
