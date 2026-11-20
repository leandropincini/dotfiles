<!-- hypa -->
## Hypa — Command Compression

Hypa is active as a PreToolUse hook.
- **Bash**: Commands are rewritten for compressed, token-efficient output.
- **Read**: Large code files are redirected through Hypa's smart reader (outline mode). Use `hypa read <file> --mode <mode>` for explicit control over read mode (full | outline | signatures | pruned | smart).
- **Read (Markdown)**: Large `.md` files are compressed to a heading outline. Use `hypa md <file> --section "<heading>"` to read a specific section, or `hypa md <file> --toc` for the full structure.
- **Compress**: Use `hypa compress` to compress text from stdin or `hypa compress --file <path>` for a file.
- **Search**: Use `hypa search <query>` to search files, symbols, or text across the project.

Run `hypa doctor` to verify setup.
<!-- /hypa -->

## Hypa — local overrides

- A Read outline that mentions the `hypa_read` MCP tool: that tool is not installed, and
  Read with offset/limit returns the same outline. Use `hypa md <file> --section "<heading>"`
  or `sed -n '<start>,<end>p' <file>` with the line numbers from the outline.
- Don't use `hypa read --mode outline|signatures` on shell scripts or config files
  (no symbols). Use the Read tool.
- Search: use `rg -n <pattern> <path>` through Bash instead of `hypa search`. hypa still
  compresses its output.
- Don't pipe commands into `hypa compress`; the hook already compresses Bash output.
  Use `hypa compress --file <path>` only for large non-code files.
- Run multi-line shell steps as separate Bash calls, or join them on one line with `;`.
  hypa drops the newlines after an `&&` chain.
