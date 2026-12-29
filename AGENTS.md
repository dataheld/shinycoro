## nullkomma

This project's development environment comes from [nullkomma](https://github.com/dataheld/nullkomma).
Run commands inside its dev shell: `nix develop --command <command>`.
Don't rely on `direnv exec`:
direnv blocks each new Git worktree until the user allows it.
`nk` lists the project's workflows;
`nk <name> [args]` runs one in the working tree.
Under `process-compose up`, tasks that rerun on changes may run in a temporary copy.

Workflows that serve until stopped, such as previews,
also start their prerequisites.
Run them in the background,
read the logs of each process with `process-compose process logs <name>`,
and stop them with `process-compose down`.
Each working tree has its own process-compose server.

Check your work locally, from fastest to strictest:

1. While you work, run the narrowest task that covers the change.
1. Before you report a change as done, run `nk all`, then `nk flake-check`,
   and fix what fails.
   `nk all` formats, builds and runs every check in the working tree.
   `nk flake-check` runs all checks sandboxed, as CI does,
   and sees only files that Git tracks: `git add` new files first.

Skills for nullkomma itself are in `.agents/skills/nk-*`.
Entering the dev shell links the version that this checkout locks,
so enter it before you read one, and read the `SKILL.md` there.
A skill of the same name that your harness lists can be another version:
in a Git worktree, some harnesses load skills from the main checkout.
