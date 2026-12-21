# Workboard

> **Palette:** `Workboard: Open`, `Workboard: Next Waiting Agent` · **Menu:** View → Workboard · **Orchestrator dock:** the **Board** button beside **+ New**

The Workboard is a full-screen kanban board, Trello-style: named boards, columns you edit, and cards you move between them. A card can be a task you wrote down, or one of the things the editor knows about: an [Orchestrator](./orchestrator.md) workspace and its coding agent, an agent running outside the editor, or a session found in your agents' history. They are all the same kind of card, drawn the same way; only where they come from differs.

You start with two boards:

- **Agents**: every Orchestrator workspace and agent session, in **Backlog**, **Needs me**, **Working**, **Review** and **Shipped**. Cards place themselves by what their agent is doing, so you can see at a glance which agents are waiting on you, which have finished, and which are still working. Press `Enter` on a card to open that workspace.
- **Tasks**: your own cards, in **To do**, **Doing** and **Done**. Nothing else is needed: it works without the Orchestrator.

![The Workboard's Inbox lens: a workspace waiting on a question, two ready to review, one working and two parked, each with its project, branch and changes](/images/workboard-inbox.png)

## Boards

The board's name, at the top left, switches between boards; its last entry, **+ New board…** (or **Workboard: New Board**), makes one. `Alt+←` and `Alt+→` step to the board before or after. The board reopens on the one you used last, and each board on the card you left it on.

**Board…** in the header (`Alt+B`, or **Workboard: Board Settings**) changes the current board: its name, and which kinds of card it shows — your own cards, Orchestrator workspaces, agents running outside the editor, sessions found in history, and any a plugin adds. A new board starts with only your own cards, in To do / Doing / Done. **Delete board** removes a board and the cards made on it (it asks first); workspaces and sessions it showed are not touched.

**Columns** in the header (`Alt+C`, or **Workboard: Columns**) edits the current board's columns: rename one in place, move it with **↑** **↓**, remove it with **✕** (its cards move to the first column), or **+ Add column**. `Ctrl+S` saves.

## Cards

Press `Alt+A` (or **+ Card**) to add a card to the column under the cursor. A card has:

- a **title**;
- **labels**, typed comma-separated (`bug, urgent`; `UI` and `ui` are one label), shown as coloured words with a `·` between them;
- a **due date**, `YYYY-MM-DD`, shown on the card as *due tomorrow*, *due Dec 25* (with the year when it is not this one), or in red once overdue;
- **notes**, free text, marked on the card with **≡**;
- its **column**.

`Tab` walks the fields and `Ctrl+S` saves; a field it cannot save gets the keyboard and says why. `Esc` goes back to the board, asking first if you changed anything. `Enter` (or `Alt+E`) on one of your cards opens it again; `Delete` (or `Alt+D`) deletes it, after asking.

A new card goes to the bottom of its column, and the cards stay in the order you put them. To move one, drag it with the mouse — to another column, or up or down its own. The card leaves a gap where it was; the column under the pointer opens one where it would land, pushing its cards down; drop it, and it takes that place while the gap it left closes. Let go anywhere off the board and it goes back. From the keyboard, `Shift+←` / `Shift+→` move the card under the cursor a column, and `Shift+↑` / `Shift+↓` one place up or down; the card slides there the same way, an outline of it opening at its new place while the gap it left closes (with `editor.animations` off, it moves at once). Your cards and boards are saved with the editor, so they are the same in every project. Each card and each board is saved on its own, so two Fresh windows open at once (two projects) never overwrite each other's; one shows what the other added the next time it starts.

## The Agents board

The state symbols are the Orchestrator dock's own: **●** waiting on you, **✓** finished work you haven't looked at, **\*** working, **·** idle. The time on each card is how long it has been in that state, counted from when the Workboard first saw it.

A board that shows agents has three more ways to look at them. `Tab` / `Shift+Tab` cycle through the lenses, and `Alt+1`–`Alt+4` pick one directly. The card under the cursor stays under it when you switch, scrolled into view.

| Lens | What it shows |
| --- | --- |
| **Inbox** | Sorted by what needs you: **Needs you** (agent asked a question), **Ready to review** (finished, unseen), **Working**, **Parked**, then **Detected** (sessions found in history, newest first). In the first two, the one that has waited longest is on top. A waiting agent's question is its status; a workspace whose create failed waits here too, with the reason. |
| **Projects** | One group per project, resolved the way **Import sessions** resolves one: by the repository's git remote (`origin`, else the first remote), so every worktree of a repo and every clone of it, wherever it sits on disk, lands in the same group, and the ssh and https forms of one URL match. A repository with no remote is grouped by its own folder (so each of its worktrees gets its own group), anything else by its directory. A cloud session joins the group of the GitHub repository it works on. |
| **Folders** | The Orchestrator dock's folders, in the dock's order, so an arrangement you made by hand is one key away: **Not in a folder** first, as the dock lists unfiled workspaces above its folders, then each folder. Empty folders are listed too, so there is somewhere to drop. Drag a workspace onto a folder (or onto a workspace in it) to file it there; drop it on **Not in a folder** to unfile it. Sessions outside the editor are listed under **Outside the editor**; they are not filed from the board, and dropping one on a folder says so. |
| **Board** | The board's columns. |

The list lenses are tables: a heading per group (`←` / `→` or a click fold it), then a row per card with its status, project, branch, working-tree changes and how long it has been in its state. Your own cards appear only on the Board lens.

![The Workboard's Board lens: cards sorted into Backlog, Needs me, Working, Review and Shipped columns](/images/workboard-board.png)

### How the Board places cards

A card you made stays in the column you put it in. Any other card goes to a column on its own, from its agent's state — to the column that is *for* that state:

| State | Column (on the Agents board) |
| --- | --- |
| Waiting on you | Needs me |
| Working, or still being created | Working |
| A create that failed (retry or dismiss it from the dock) | Needs me |
| Finished, not yet looked at | Review |
| Idle, with uncommitted or unpushed work | Review |
| Idle and clean | Backlog |
| Found in history | Backlog |

On a board whose columns are not for any of these, such a card goes to the first column. Nothing on a workspace says it was merged, so **Shipped** is reached only by hand: drag a card to another column (or press `Shift+←` / `Shift+→`) to pin it there. Within a column these cards stay sorted by what needs you, ahead of your own cards. A pinned card shows **⊙** and stays where you put it while its agent's state changes. Press `Alt+P` to unpin it. Moving a card back onto its own column removes the pin. Pins are saved per board and survive restarts.

### Sessions outside the editor

Besides the Orchestrator's workspaces, the Agents board lists:

- **Agents running outside the editor**: the Claude Code and Codex sessions the Orchestrator dock lists under its external sessions (in a terminal, in Claude Desktop or an editor extension, in the cloud), except those a workspace already stands for. They are placed by their state like workspaces: a waiting one is in **Needs you** with its question. `Enter` opens one as the dock's **Open** does. One that opens outside the editor (a Codex Cloud task's page in the browser, a session in Claude Desktop) asks first, in a dialog over the board that shows the exact command Fresh will run, so a stray double click does not launch a program; once opened, the board stays open on its card. `Esc` or **Cancel** answers no without closing the board.
- **Detected sessions**: what the Orchestrator's **Import sessions** finds on every reachable machine (Claude Code and Codex transcripts, tmux and other multiplexer panes, other orchestrators' worktrees) and was active in the last 14 days. A session whose directory is already on the board, as a workspace or a running session, is left out: that card is the one for the work. `Enter` opens the New Workspace form filled in to resume it, as Import sessions does.

Both are refreshed when the board opens and periodically while it is open. The status-bar beacon and **Next Waiting Agent** count only the editor's own workspaces, since there is nowhere in the editor to jump to for the others.

## Keys

The list lenses are ordinary lists, so they answer the keys and the mouse the way every list in Fresh does: `↑` `↓` `Home` `End` move, a click selects, a double click or `Enter` opens; on a heading, `←` `→`, `Enter` or a click fold it. The wheel scrolls one row per notch. The Board lens is a board: `↑` `↓` move within a column, `←` `→` to the card beside in the next column that has cards (empty columns are skipped; stepping back lands on the card you came from), `Home` / `End` to a column's ends; each column scrolls on its own, a row per notch.

| Key | Action |
| --- | --- |
| `Enter`, `Alt+E` | Open the card: your own in its editor; a workspace, which closes the board (if it cannot be opened, the board stays, with the reason); a session that opens outside the editor asks first and leaves the board open |
| `Alt+A` | Add a card to the column under the cursor (from a list lens, on the Board; cancelling goes back) |
| `Alt+C`, `Alt+B` | The board's columns; the board's settings |
| `Delete`, `Alt+D` | Delete your card (asks first) |
| Drag, `Shift+←` `Shift+→` `Shift+↑` `Shift+↓` | Board: move the card to another column, or up or down its own |
| `Alt+P` | Board: unpin the card |
| `Alt+←` `Alt+→` | The board before or after |
| `Alt+N` | Move to the next card that needs you: each waiting one, then each finished one, then round again |
| `Tab` / `Shift+Tab`, `Alt+1`–`Alt+4` | Change lens (on a board that shows agents) |
| `Ctrl+P` | The command palette, over the board |
| `Esc` | Close (from a page, back to the board) |

The board's shortcuts are `Alt` chords rather than plain letters, so a letter typed on the board is never taken as a command. The header shows each one beside what it does, and the hint line at the bottom what the keys do to the card under the cursor; on a narrow screen both drop what does not fit, `Esc` last.

## Status-bar beacon

While any agent is waiting on you or has finished unseen work, the status bar shows a count such as `● 2 waiting  ✓ 1 done`. When nothing needs you it is empty and takes no room. Click it, or run **Workboard: Next Waiting Agent**, to jump to the agent that has waited longest (or, if none is waiting, the oldest finished work). The jump never picks the workspace you are already in.

The beacon adds itself to the right of the status bar for the current run, without editing `config.json`. To place it yourself, put `{workboard:attention}` in `editor.status_bar.left` or `editor.status_bar.right`. To turn it off, set **Plugins → workboard → Status Bar Beacon** (`status_bar_beacon`) to off in the Settings UI.

## From a script

The plugin exports a small API for `init.ts` or [scripts](./scripting.md):

```ts
const board = editor.getPluginApi("workboard");
board?.setBoard("Tasks"); // a board's name or id; anything else throws
board?.setLens("board");  // "inbox" | "projects" | "folders" | "board"; anything else throws
board?.open();
```

Every kind of card comes from a *source* behind one interface — the editor's own (workspaces, outside agents, found sessions, your cards) and any a plugin adds with `registerSource`: another agent's sessions, a CI queue, an issue tracker. A board shows a source once it is turned on in **Board…** (the Agents board shows every source but your cards' by default, those added later included). The board asks `list()` on every refresh, so it answers from what it has; `refresh()` is where to fetch, and it is called when the board opens and every `refreshMs` while it stays open:

```ts
const board = editor.getPluginApi("workboard");
const unregister = board?.registerSource({
  id: "my-agents",
  label: "My agents",
  kind: "running", // or "history": listed under Detected, parked on the Board
  list: () => mySessions.map((s) => ({
    id: s.id,
    title: s.name,
    state: s.waiting ? "blocked" : "working", // "done" | "idle" | "unknown"; omit for a plain card
    cwd: s.dir,               // grouped into its project by the board
    question: s.prompt,       // shown while it waits
    labels: s.tags,           // also: due ("YYYY-MM-DD"), notes, detail, changes
  })),
  refresh: () => fetchMySessions(),
  refreshMs: 60_000,
  open: (id) => attach(id),   // return a string to show why it could not open
  // When opening shows nothing in the editor: where it opens and the exact
  // commands (argv) it runs. The board shows them and asks first, then
  // stays open. Return null for an item that opens in the editor.
  opensOutside: (id) => ({ where: "your browser", url: pageOf(id), commands: [["xdg-open", pageOf(id)]] }),
  // Optional: keep each card in a column of your own, and in an order:
  // `before` is the id of your card it was dropped just above (null: the
  // bottom; omitted: only the column changed). Report the order back as
  // each item's `rank`. Return true when stored; without `move`, a card
  // moved by hand is pinned on that board.
  move: (id, column, before) => store.place(id, column, before),
});
```

A source of kind `"tasks"` that implements `create`, `update`, `remove` and `move` gets the card editor: its cards are made, edited, moved and deleted on the board itself, as your own cards are.

Bind a key to **Workboard: Open** in the [keybinding editor](./keybinding-editor.md) to bring the board up from anywhere, including from inside an agent's terminal.
