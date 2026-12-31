# FPC Mindmap

FPC Mindmap is a local knowledge base for facts, ideas, decisions, and quotes.
Capture notes in the desktop app, then use an AI assistant to search and link
them through the built-in Model Context Protocol (MCP) server. Your notes and
their links are stored in a SQLite database.

![FPC Mindmap desktop form for adding a note](preview.png)

## Getting started

1. On first launch, choose a database file or keep the default `mindmap.db`
   in your user configuration directory. Confirm with **OK**.
2. Select a **Kind**, enter your note in **Facts**, and optionally add
   comma-separated **Keywords** and a **Source**.
3. Uncheck **Close after add** if you want to enter more notes or keep the
   MCP server running. Click **Add** (or press Ctrl+Enter) to save.
4. **Search and edit ...** shows all stored entries with their links. There you
   can correct them, mark them as outdated or restore them.

## Connecting an AI assistant

Keep FPC Mindmap open and point your MCP client's HTTP connection to
`http://127.0.0.1:8000/mcp`. You can change the port in **Settings** (gear icon).
Chat takes place in the external client, not in the desktop app.

For example, after saving decisions with the keyword `backup`, ask your
assistant: "Which decisions did I record about backups, and what sources did I cite?"

**Read access** requires no token. Local clients can use:

- `search_facts` to search text, keywords, and sources or filter by kind and
  creation date. Searches exclude outdated entries by default.
- `get_fact` to retrieve an entry by ID together with its links.
- `get_stats` to see entry and link counts, a breakdown by kind, and keyword usage.

**Write access** is disabled while **MCP Write Token** is empty. To enable it,
click **Generate** in **Settings**, save with **OK**, and configure your client
to send `Authorization: Bearer <token>` with the generated value.

- `add_fact` and `update_fact` create or edit entries.
- `link_facts` creates a directed link between two entries with an optional reason.
- `mark_outdated` marks an entry as outdated or restores it without deleting it.

## Dependencies

- **Build:** Free Pascal and Lazarus with `LCL`, `SQLDBLaz`, and `lnetvisual`
  (lNet). Run `lazbuild fpc_mindmap.lpi` from the project directory.
- **Runtime:** SQLite 3. FTS5 enables indexed full-text search. If unavailable,
  FPC Mindmap falls back to SQL `LIKE` searches.
