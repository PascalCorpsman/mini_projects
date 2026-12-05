# GFX Creator for VS Code

This folder connects VS Code Copilot to a running copy of GFX Creator.
It contains the [MCP configuration](.vscode/mcp.json) and the
[GFX Creator agent skill](.github/skills/gfx-creator/SKILL.md).

## Get started

1. Start a version of GFX Creator with MCP support. On Linux, run
   `./gfx_creator -mcp` from the application directory. On Windows, run
   `gfx_creator.exe -mcp`. Keep the application running.
2. Open this entire folder in VS Code, including the hidden `.vscode` and
   `.github` directories. If using an existing workspace, merge the server
   entry into its `.vscode/mcp.json` and copy the `gfx-creator` skill folder
   into its `.github/skills/` directory.
3. Run **MCP: List Servers** in the VS Code Command Palette and start
   **Lokaler MCP Server**. The bundled URL is `http://127.0.0.1:8000/mcp`;
   it requires VS Code and GFX Creator to run on the same machine.
4. Start a new Copilot chat in Agent mode and try:
   `/gfx-creator Get the current image and describe what you see.`

For editable project files, try `Open the GFX Creator document at <path>`
or `Save the current GFX Creator document to <path>`. These paths are on the
client side, and Copilot needs permission to read or write them. Use `get_image`
when you want a PNG rather than an editable `.gfx` file.
