@~/.claude/skills/caveman/SKILL.md

# Rules

## Code Is Memory

The code is the only record that cannot drift out of sync with itself. Comments can. A stale comment lies; a name forced to stay honest cannot. So carry meaning in names and structure, never in prose beside the code.

* Write no comments. This includes docstrings.
  * Tempted to comment *what* code does? Rename the function or variable until the comment is redundant, then delete it.
  * Tempted to comment a *section*? Extract it into a named function.
* Name a function for what it does; a reader should predict its body from its name.
* Name a variable for what it holds, not its type. No `data`, `tmp`, `result`.
* One exception: a comment may hold a URL, and only a URL, pointing to a blocking dependency issue, a bug report, or an ADR in this repo. Nothing else earns a comment.
