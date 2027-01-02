/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();

/**
 * LSP Install Help
 *
 * One plugin covering every language server whose only job was to explain
 * itself when it fails to start. Each entry below used to be its own
 * `<language>-lsp.ts` file repeating the same three handlers:
 *
 * - `lsp_server_error`  — remember the failure, put it on the status bar
 * - `lsp_status_clicked` — offer install commands in an action popup
 * - `action_popup_result` — copy a command, or disable the language's LSP
 *
 * Servers that do more than hand out install instructions (rust, asm,
 * slang) keep their own files.
 *
 * Popup ids stay `<id>-lsp-help` so repeated indicator clicks still
 * de-duplicate against the popup already on screen.
 */

/** A row that copies text to the clipboard when chosen. */
interface CopyAction {
  /** Action id reported back in `action_popup_result`. */
  id: string;
  /** Text placed on the clipboard. */
  value: string;
  /** Row label. Defaults to `Copy: <value>`. */
  label?: string;
}

/** Everything that differs between one language server and the next. */
interface ServerHelp {
  /** Stem of the popup id (`<id>-lsp-help`) and of debug lines. */
  id: string;
  /** Human-readable server name, used to build titles and status lines. */
  name: string;
  /** Languages whose LSP events this entry answers. */
  languages: string[];
  /**
   * The server commands this entry speaks for. Absent, every server of its
   * languages. Set where a plugin adds a server of its own beside the
   * language's (Check Spelling's Harper, in Markdown and Typst files), which
   * answers for itself: this entry's install help is not for it.
   */
  commands?: string[];
  /** Languages the "Disable" row turns off. Defaults to `languages`. */
  disables?: string[];
  /**
   * Popup body: one line, at most 58 characters so the popup needn't wrap
   * it. The title already says which server is missing, so only what is
   * needed to act on it: what it requires, or a catch.
   */
  message: string;
  /** Where its installation is described, for a row that copies the link. */
  url?: string;
  /** Copy rows, shown above "Disable" and "Dismiss". */
  copies?: CopyAction[];
  /** Popup title. Defaults to `<name> Language Server Not Found`. */
  title?: string;
  /** Status line for `not_found`. `{server}` expands to the command that failed. */
  notFoundStatus?: string;
  /** Status line for any other failure. `{message}` expands to the reason. */
  errorStatus?: string;
  /** Status line after disabling. Defaults to `<name> LSP disabled`. */
  disabledStatus?: string;
}

const SERVERS: ServerHelp[] = [
  {
    id: "astro",
    name: "Astro",
    languages: ["astro"],
    message: "Needs TypeScript installed in your project.",
    url: "https://github.com/withastro/language-tools",
    copies: [
      { id: "copy_npm", value: "npm install -g @astrojs/language-server" },
      { id: "copy_pnpm", value: "pnpm add -g @astrojs/language-server" },
    ],
  },
  {
    id: "bash",
    name: "Bash",
    languages: ["bash"],
    message: "Needs Node.js.",
    url: "https://github.com/bash-lsp/bash-language-server",
    copies: [
      { id: "copy_npm", value: "npm i -g bash-language-server" },
      { id: "copy_yarn", value: "yarn global add bash-language-server" },
      { id: "copy_pnpm", value: "pnpm add -g bash-language-server" },
    ],
  },
  {
    id: "clangd",
    name: "C/C++",
    languages: ["c", "cpp"],
    message: "Install clangd for completion and diagnostics.",
    copies: [
      { id: "copy_apt", value: "sudo apt install clangd" },
      { id: "copy_brew", value: "brew install llvm" },
      { id: "copy_pacman", value: "sudo pacman -S clang" },
    ],
  },
  {
    id: "clojure",
    name: "Clojure",
    languages: ["clojure"],
    message: "Install clojure-lsp for completion and diagnostics.",
    url: "https://clojure-lsp.io",
    copies: [
      { id: "copy_brew", value: "brew install clojure-lsp/brew/clojure-lsp-native" },
      { id: "copy_nix", value: "nix-shell -p clojure-lsp" },
      {
        id: "copy_script",
        value:
          "sudo bash < <(curl -s https://raw.githubusercontent.com/clojure-lsp/clojure-lsp/master/install)",
        label: "Copy: install script (Linux/macOS)",
      },
    ],
  },
  {
    id: "cmake",
    name: "CMake",
    languages: ["cmake"],
    message: "Needs Python.",
    url: "https://github.com/regen100/cmake-language-server",
    copies: [
      { id: "copy_pip", value: "pip install cmake-language-server" },
      { id: "copy_pipx", value: "pipx install cmake-language-server" },
    ],
  },
  {
    id: "css",
    name: "CSS",
    languages: ["css"],
    message: "Needs Node.js.",
    copies: [{ id: "copy_npm", value: "npm install -g vscode-langservers-extracted" }],
  },
  {
    id: "dart",
    name: "Dart",
    languages: ["dart"],
    message: "Comes with the Dart and Flutter SDKs.",
    url: "https://dart.dev/get-dart",
    copies: [
      { id: "copy_brew", value: "brew install dart" },
      { id: "copy_apt", value: "sudo apt install dart" },
      { id: "copy_choco", value: "choco install dart-sdk", label: "Copy: choco install dart-sdk (Windows)" },
    ],
  },
  {
    id: "elixir",
    name: "Elixir",
    languages: ["elixir"],
    message: "Needs Elixir and Erlang/OTP.",
    url: "https://github.com/elixir-lsp/elixir-ls",
    copies: [
      { id: "copy_brew", value: "brew install elixir-ls" },
      { id: "copy_nix", value: "nix-env -iA nixpkgs.elixir-ls" },
    ],
  },
  {
    id: "erlang",
    name: "Erlang",
    languages: ["erlang"],
    message: "erlang_ls is archived; ELP is its successor.",
    url: "https://github.com/WhatsApp/erlang-language-platform",
    copies: [
      { id: "copy_brew", value: "brew install erlang_ls" },
      { id: "copy_nix", value: "nix-env -iA nixpkgs.erlang-ls" },
    ],
  },
  {
    id: "fsharp",
    name: "F#",
    languages: ["fsharp"],
    message: "Needs the .NET SDK.",
    url: "https://github.com/fsharp/FsAutoComplete",
    copies: [
      { id: "copy_dotnet", value: "dotnet tool install -g fsautocomplete" },
      { id: "copy_brew", value: "brew install fsautocomplete" },
      { id: "copy_nix", value: "nix-env -iA nixpkgs.fsautocomplete" },
    ],
  },
  {
    id: "gdscript",
    name: "GDScript",
    languages: ["gdscript"],
    // Godot hosts the server itself; the "server command" here is only the
    // connector that reaches it, so the wording differs from the rest.
    title: "GDScript Language Server Unavailable",
    notFoundStatus: `GDScript LSP connector '{server}' not found. Click status bar for help.`,
    errorStatus: "GDScript LSP error. Start Godot with the project open and check port 6005.",
    message: "Open the project in Godot; connecting needs netcat.",
    copies: [
      { id: "copy_macos", value: "brew install netcat" },
      { id: "copy_debian", value: "sudo apt install netcat-openbsd" },
      { id: "copy_arch", value: "sudo pacman -S openbsd-netcat" },
    ],
  },
  {
    id: "gleam",
    name: "Gleam",
    languages: ["gleam"],
    message: "Comes with Gleam.",
    url: "https://gleam.run/getting-started/installing/",
    copies: [
      { id: "copy_brew", value: "brew install gleam" },
      { id: "copy_cargo", value: "cargo install gleam" },
      { id: "copy_nix", value: "nix-env -iA nixpkgs.gleam" },
    ],
  },
  {
    id: "go",
    name: "Go",
    languages: ["go"],
    message: "Install gopls for completion and diagnostics.",
    copies: [{ id: "copy_go", value: "go install golang.org/x/tools/gopls@latest" }],
  },
  {
    id: "graphql",
    name: "GraphQL",
    languages: ["graphql"],
    message: "Needs Node.js and a .graphqlrc config.",
    url: "https://github.com/graphql/graphiql/tree/main/packages/graphql-language-service-cli",
    copies: [
      { id: "copy_npm", value: "npm i -g graphql-language-service-cli" },
      { id: "copy_yarn", value: "yarn global add graphql-language-service-cli" },
    ],
  },
  {
    id: "haskell",
    name: "Haskell",
    languages: ["haskell"],
    message: "Install with GHCup; it must match your GHC version.",
    url: "https://haskell-language-server.readthedocs.io",
    copies: [
      { id: "copy_ghcup", value: "ghcup install hls" },
      { id: "copy_brew", value: "brew install haskell-language-server" },
      { id: "copy_nix", value: "nix-env -iA nixpkgs.haskell-language-server" },
    ],
  },
  {
    id: "html",
    name: "HTML",
    languages: ["html"],
    message: "Needs Node.js.",
    copies: [{ id: "copy_npm", value: "npm install -g vscode-langservers-extracted" }],
  },
  {
    id: "java",
    name: "Java",
    languages: ["java"],
    message: "Install jdtls for completion and diagnostics.",
    copies: [
      {
        id: "copy_url",
        value: "https://github.com/eclipse-jdtls/eclipse.jdt.ls#installation",
        label: "Copy install URL",
      },
    ],
  },
  {
    id: "json",
    name: "JSON",
    languages: ["json"],
    message: "Needs Node.js.",
    copies: [{ id: "copy_npm", value: "npm install -g vscode-langservers-extracted" }],
  },
  {
    id: "julia",
    name: "Julia",
    languages: ["julia"],
    message: "Needs Julia; the first start is slow.",
    url: "https://github.com/julia-vscode/LanguageServer.jl",
    copies: [{ id: "copy_julia", value: 'julia -e \'using Pkg; Pkg.add("LanguageServer")\'' }],
  },
  {
    id: "kotlin",
    name: "Kotlin",
    languages: ["kotlin"],
    message: "For Gradle and Maven projects; no .kts support yet.",
    copies: [
      { id: "copy_brew", value: "brew install JetBrains/utils/kotlin-lsp" },
      {
        id: "copy_url",
        value: "https://github.com/Kotlin/kotlin-lsp/releases",
        label: "Copy releases URL",
      },
    ],
  },
  {
    id: "latex",
    name: "LaTeX",
    languages: ["latex"],
    message: "Install texlab for completion and diagnostics.",
    copies: [
      {
        id: "copy_url",
        value: "https://github.com/latex-lsp/texlab#installation",
        label: "Copy install URL",
      },
    ],
  },
  {
    id: "lua",
    name: "Lua",
    languages: ["lua"],
    message: "Install LuaLS for completion and diagnostics.",
    url: "https://luals.github.io/#install",
    copies: [
      { id: "copy_brew", value: "brew install lua-language-server" },
      { id: "copy_pacman", value: "sudo pacman -S lua-language-server" },
      { id: "copy_nix", value: "nix-env -i lua-language-server" },
    ],
  },
  {
    id: "marksman",
    name: "Markdown",
    languages: ["markdown"],
    commands: ["marksman"],
    message: "Install marksman for wiki-links and navigation.",
    copies: [
      {
        id: "copy_url",
        value: "https://github.com/artempyanykh/marksman#how-to-install",
        label: "Copy install URL",
      },
    ],
  },
  {
    id: "nim",
    name: "Nim",
    languages: ["nim"],
    message: "Needs Nim and nimble.",
    url: "https://github.com/nim-lang/langserver",
    copies: [
      { id: "copy_nimble", value: "nimble install nimlangserver" },
      { id: "copy_choosenim", value: "choosenim stable && nimble install nimlangserver" },
    ],
  },
  {
    id: "nix",
    name: "Nix",
    languages: ["nix"],
    message: "Install nil, or nixd for more completions.",
    url: "https://github.com/oxalica/nil",
    copies: [
      { id: "copy_nix_profile", value: "nix profile install github:oxalica/nil" },
      { id: "copy_nix_env", value: "nix-env -iA nixpkgs.nil" },
      { id: "copy_nixd", value: "nix profile install nixpkgs#nixd" },
    ],
  },
  {
    id: "nushell",
    name: "Nushell",
    languages: ["nushell"],
    message: "Comes with Nushell.",
    url: "https://www.nushell.sh/book/installation.html",
    copies: [
      { id: "copy_cargo", value: "cargo install nu" },
      { id: "copy_brew", value: "brew install nushell" },
      { id: "copy_winget", value: "winget install nushell", label: "Copy: winget install nushell (Windows)" },
    ],
  },
  {
    id: "ocaml",
    name: "OCaml",
    languages: ["ocaml"],
    message: "Install it in your current opam switch.",
    url: "https://github.com/ocaml/ocaml-lsp",
    copies: [
      { id: "copy_opam", value: "opam install ocaml-lsp-server" },
      { id: "copy_nix", value: "nix-env -iA nixpkgs.ocaml-lsp" },
    ],
  },
  {
    id: "odin",
    name: "Odin",
    languages: ["odin"],
    message: "Install OLS for completion and diagnostics.",
    url: "https://github.com/DanielGavin/ols",
  },
  {
    id: "perl",
    name: "Perl",
    languages: ["perl"],
    message: "Install PerlNavigator (needs Node.js).",
    url: "https://github.com/bscan/PerlNavigator",
    copies: [
      { id: "copy_npm", value: "npm install -g perlnavigator-server" },
      { id: "copy_cpan", value: "cpanm Perl::LanguageServer" },
    ],
  },
  {
    id: "php",
    name: "PHP",
    languages: ["php"],
    message: "Needs PHP and Composer.",
    url: "https://phpactor.readthedocs.io",
    copies: [
      { id: "copy_composer", value: "composer global require phpactor/phpactor" },
      { id: "copy_brew", value: "brew install phpactor" },
      { id: "copy_alt", value: "npm i -g intelephense", label: "Alternative: npm i -g intelephense" },
    ],
  },
  {
    id: "protobuf",
    name: "Protobuf",
    languages: ["protobuf"],
    message: "Install the Buf CLI for completion and linting.",
    url: "https://buf.build/docs/installation",
    copies: [
      { id: "copy_brew", value: "brew install bufbuild/buf/buf" },
      { id: "copy_npm", value: "npm i -g @bufbuild/buf" },
      { id: "copy_go", value: "go install github.com/bufbuild/buf/cmd/buf@latest" },
    ],
  },
  {
    id: "python",
    name: "Python",
    languages: ["python"],
    message: "Install pylsp for completion and diagnostics.",
    copies: [
      { id: "copy_pipx", value: "pipx install python-lsp-server" },
      { id: "copy_pip", value: "pip install python-lsp-server" },
      { id: "copy_pip_all", value: "pip install 'python-lsp-server[all]'" },
    ],
  },
  {
    id: "r",
    name: "R",
    languages: ["r"],
    message: "Needs R and its languageserver package.",
    url: "https://github.com/REditorSupport/languageserver",
    copies: [
      { id: "copy_r", value: 'R -e \'install.packages("languageserver")\'' },
      { id: "copy_conda", value: "conda install -c conda-forge r-languageserver" },
    ],
  },
  {
    id: "ruby",
    name: "Ruby",
    languages: ["ruby"],
    message: "Needs Ruby and RubyGems.",
    url: "https://solargraph.org/guides/getting-started",
    copies: [
      { id: "copy_gem", value: "gem install solargraph" },
      { id: "copy_bundler", value: "bundle add solargraph --group development" },
      { id: "copy_alt", value: "gem install ruby-lsp", label: "Alternative: gem install ruby-lsp" },
    ],
  },
  {
    id: "scala",
    name: "Scala",
    languages: ["scala"],
    message: "Needs Java 11+ and Coursier.",
    url: "https://scalameta.org/metals/docs/editors/overview",
    copies: [
      { id: "copy_coursier", value: "cs install metals" },
      { id: "copy_brew", value: "brew install coursier/formulas/coursier && cs install metals" },
    ],
  },
  {
    id: "solidity",
    name: "Solidity",
    languages: ["solidity"],
    message: "Needs Node.js.",
    url: "https://github.com/NomicFoundation/hardhat-vscode",
    copies: [{ id: "copy_npm", value: "npm i -g @nomicfoundation/solidity-language-server" }],
  },
  {
    id: "sql",
    name: "SQL",
    languages: ["sql"],
    message: "Needs a config.yml with your database connection.",
    url: "https://github.com/sqls-server/sqls",
    copies: [
      { id: "copy_go", value: "go install github.com/sqls-server/sqls@latest" },
      { id: "copy_brew", value: "brew install sqls" },
      { id: "copy_npm", value: "npm install -g sql-language-server" },
    ],
  },
  {
    id: "svelte",
    name: "Svelte",
    languages: ["svelte"],
    message: "Needs Node.js.",
    url: "https://github.com/sveltejs/language-tools",
    copies: [
      { id: "copy_npm", value: "npm install -g svelte-language-server" },
      { id: "copy_pnpm", value: "pnpm add -g svelte-language-server" },
    ],
  },
  {
    id: "swift",
    name: "Swift",
    languages: ["swift"],
    message: "Comes with the Swift toolchain (Xcode tools on macOS).",
    url: "https://github.com/swiftlang/sourcekit-lsp",
    copies: [
      { id: "copy_macos", value: "xcode-select --install" },
      { id: "copy_xbs", value: "brew install xcode-build-server" },
    ],
  },
  {
    id: "tailwindcss",
    name: "Tailwind CSS",
    languages: ["tailwindcss"],
    message: "Needs Tailwind CSS configured in your project.",
    url: "https://github.com/tailwindlabs/tailwindcss-intellisense",
    copies: [
      { id: "copy_npm", value: "npm install -g @tailwindcss/language-server" },
      { id: "copy_pnpm", value: "pnpm add -g @tailwindcss/language-server" },
    ],
  },
  {
    id: "templ",
    name: "Templ",
    languages: ["templ"],
    message: "Install templ for completion and diagnostics.",
    copies: [
      {
        id: "copy_url",
        value: "https://templ.guide/quick-start/installation",
        label: "Copy install URL",
      },
    ],
  },
  {
    id: "terraform",
    name: "Terraform",
    languages: ["terraform"],
    message: "Install terraform-ls for completion and diagnostics.",
    url: "https://github.com/hashicorp/terraform-ls",
    copies: [
      { id: "copy_brew", value: "brew install hashicorp/tap/terraform-ls" },
      { id: "copy_choco", value: "choco install terraform-ls", label: "Copy: choco install terraform-ls (Windows)" },
      { id: "copy_nix", value: "nix-env -i terraform-ls" },
    ],
  },
  {
    id: "toml",
    name: "TOML",
    languages: ["toml"],
    message: "Install Taplo for completion and validation.",
    url: "https://taplo.tamasfe.dev/cli/installation.html",
    copies: [
      { id: "copy_cargo", value: "cargo install taplo-cli --locked" },
      { id: "copy_npm", value: "npm i -g @taplo/cli" },
      { id: "copy_brew", value: "brew install taplo" },
    ],
  },
  {
    id: "typescript",
    name: "TypeScript",
    languages: ["typescript", "javascript", "typescriptreact", "javascriptreact"],
    // The React variants share the server, but only the two base languages
    // can be switched off.
    disables: ["typescript", "javascript"],
    disabledStatus: "TypeScript/JavaScript LSP disabled",
    message: "Needs Node.js.",
    copies: [
      { id: "copy_npm", value: "npm install -g typescript-language-server typescript" },
      { id: "copy_yarn", value: "yarn global add typescript-language-server typescript" },
      { id: "copy_pnpm", value: "pnpm add -g typescript-language-server typescript" },
    ],
  },
  {
    id: "typst",
    name: "Typst",
    languages: ["typst"],
    commands: ["tinymist"],
    message: "Install Tinymist for completion and diagnostics.",
    url: "https://github.com/Myriad-Dreamin/tinymist",
    copies: [
      { id: "copy_cargo", value: "cargo install tinymist" },
      { id: "copy_brew", value: "brew install tinymist" },
      { id: "copy_nix", value: "nix-env -iA nixpkgs.tinymist" },
    ],
  },
  {
    id: "vue",
    name: "Vue",
    languages: ["vue"],
    message: "Also install @vue/typescript-plugin for TypeScript.",
    url: "https://github.com/vuejs/language-tools",
    copies: [
      { id: "copy_npm", value: "npm install -g @vue/language-server" },
      { id: "copy_pnpm", value: "pnpm add -g @vue/language-server" },
    ],
  },
  {
    id: "yaml",
    name: "YAML",
    languages: ["yaml"],
    message: "Needs Node.js.",
    url: "https://github.com/redhat-developer/yaml-language-server",
    copies: [
      { id: "copy_npm", value: "npm i -g yaml-language-server" },
      { id: "copy_yarn", value: "yarn global add yaml-language-server" },
      { id: "copy_pnpm", value: "pnpm add -g yaml-language-server" },
    ],
  },
  {
    id: "zig",
    name: "Zig",
    languages: ["zig"],
    message: "Install zls for completion and diagnostics.",
    copies: [
      {
        id: "copy_url",
        value: "https://github.com/zigtools/zls#installation",
        label: "Copy install URL",
      },
    ],
  },
];

/** Language -> entry, and popup id -> entry, built once at load. */
const byLanguage = new Map<string, ServerHelp>();
const byPopupId = new Map<string, ServerHelp>();
/** Ids of the entries whose server failed, until the language's LSP is disabled. */
const failures = new Set<string>();

function popupIdFor(help: ServerHelp): string {
  return `${help.id}-lsp-help`;
}

/** The copy rows: the install commands, then the link. */
function copiesOf(help: ServerHelp): CopyAction[] {
  const link = help.url ? [{ id: "copy_site", value: help.url, label: `Copy URL: ${help.url}` }] : [];
  return [...(help.copies ?? []), ...link];
}

/** Substitute a template placeholder without `String.replace`'s `$` escapes. */
function fill(template: string, placeholder: string, value: string): string {
  return template.split(placeholder).join(value);
}

for (const help of SERVERS) {
  for (const language of help.languages) {
    byLanguage.set(language, help);
  }
  byPopupId.set(popupIdFor(help), help);
}

editor.on("lsp_server_error", (data) => {
  const help = byLanguage.get(data.language);
  if (!help || (help.commands && !help.commands.includes(data.server_command))) return;

  editor.debug(`lsp_help: ${help.id}: server error - ${data.error_type}: ${data.message}`);
  failures.add(help.id);

  if (data.error_type === "not_found") {
    const template =
      help.notFoundStatus ?? `${help.name} LSP server '{server}' not found. Click status bar for help.`;
    editor.setStatus(fill(template, "{server}", data.server_command));
  } else {
    const template = help.errorStatus ?? `${help.name} LSP error: {message}`;
    editor.setStatus(fill(template, "{message}", data.message));
  }
});

editor.on("lsp_status_clicked", (data) => {
  const help = byLanguage.get(data.language);
  if (!help) return;
  if (!failures.has(help.id)) return;

  editor.debug(`lsp_help: ${help.id}: status clicked, showing help popup`);

  const actions = copiesOf(help).map((copy) => ({
    id: copy.id,
    label: copy.label ?? `Copy: ${copy.value}`,
  }));
  actions.push({ id: "disable", label: `Disable ${help.name} LSP` });
  actions.push({ id: "dismiss", label: "Dismiss (ESC)" });

  editor.showActionPopup({
    id: popupIdFor(help),
    title: help.title ?? `${help.name} Language Server Not Found`,
    message: help.message,
    actions,
  });
});

editor.on("action_popup_result", (data) => {
  const help = byPopupId.get(data.popup_id);
  if (!help) return;

  editor.debug(`lsp_help: ${help.id}: action selected - ${data.action_id}`);

  if (data.action_id === "disable") {
    for (const language of help.disables ?? help.languages) {
      editor.disableLspForLanguage(language);
    }
    editor.setStatus(help.disabledStatus ?? `${help.name} LSP disabled`);
    failures.delete(help.id);
    return;
  }

  // Closing without acting on the popup.
  if (data.action_id === "dismiss" || data.action_id === "dismissed") return;

  const copy = copiesOf(help).find((candidate) => candidate.id === data.action_id);
  if (!copy) {
    editor.debug(`lsp_help: ${help.id}: unknown action: ${data.action_id}`);
    return;
  }
  editor.setClipboard(copy.value);
  editor.setStatus("Copied: " + copy.value);
});

editor.debug(`lsp_help: plugin loaded (${SERVERS.length} language servers)`);
