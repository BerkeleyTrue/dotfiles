---
name: forgejo-tea-deps
description: >-
  Create or read issue dependencies on a Forgejo or Gitea instance — the
  "blocked by" / "blocking" relation between issues — with the `fj` CLI. Use
  whenever a task involves making one issue depend on, block, or be blocked by
  another, or listing an issue's blockers, on Forgejo/Gitea (including repos
  managed with the `tea` CLI). `tea` itself CANNOT set these edges, so reach for
  this skill instead of `tea` the moment the work is about issue dependencies,
  blocks, or sub-issue blocking relations. Triggers: "blocked by", "blocking",
  "depends on", "issue dependency", "block this issue", "forgejo", "gitea",
  "tea".
---

# Forgejo Tea Dep

`tea` (through at least v0.16.0) has no command for issue dependencies, blocks,
or sub-issues — only `list`, `create`, `edit`, `reopen`, `close`. Use `tea` to
create the issues, then use **`fj`** to set the edges over the REST API.

`fj` lives at `~/.local/bin/fj`. It reads the host and API token from the login
`tea` already stored in `~/.config/tea/config.yml`, so there is nothing extra to
configure.

## Commands

```
fj -R owner/repo blocked-by <issue> <blocker>...   issue is blocked by blocker(s)
fj -R owner/repo unblock    <issue> <blocker>       drop a blocker from issue
fj -R owner/repo deps       <issue>                 list what blocks issue
fj -R owner/repo check                              are dependencies enabled?
```

`-R owner/repo` is required on every command. `-L name` picks a non-default
`tea` login; `--host url` overrides the login's host. Run `fj -h` for the full
help. `<issue>` and `<blocker>` are issue numbers as shown in the UI.

## Rules

- For "A is blocked by B" run `fj -R owner/repo blocked-by A B`. One edge, set
  from A's side. Do not also set the reverse — it is redundant, not additive.
- Express "A blocked by B and C" as `fj ... blocked-by A B C` (one edge each).
- Create the issues first (with `tea`), then the edges, so every number exists.
- If `fj ... check` reports dependencies disabled, enable "Dependencies" under
  the repo's issue settings before setting edges.
- A blocked issue cannot be closed in the UI until every blocker is resolved;
  closing a blocker (including "won't fix") satisfies the dependency.
