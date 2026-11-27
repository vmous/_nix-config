---
name: commit-workflow
description: Create a git commit the user's way - the user picks the files, the workflow sets the message's sections (subject, body, references, tests) and leaves their wording to a commit-message skill where one is installed, and nothing is committed until the user agrees to the message. Use whenever asked to commit or to write a commit message, when a commit is needed, or when another workflow such as a pull request needs one.
---

# Commit workflow

1. **Pick the files.** List the modified, staged and untracked files
   (`git status --porcelain`). Ask the user which to include: offer a
   multi-select if the client has one, otherwise a list they can edit.
   Stage exactly those paths; never `git add -A` or `git add .`.
2. **Gather context.**
   - The template: `git config --type=path --get commit.template` (if
     unset, follow the history).
   - Recent `git log` messages, for subject scopes and sections, not for
     length.
     Where the history disagrees with the repository's `AGENTS.md` or
     `CLAUDE.md`, those files win.
   - The staged changes, including changes the agent didn't make.
3. **Upkeep check** (`references/upkeep-check.md`): propose instruction
   updates for conventions the work settled. Stage the ones the user
   includes.
4. **Write the message.** A repository whose `AGENTS.md` or history
   clearly uses another format keeps it; otherwise:
   - Give the message the sections in `references/message-guide.md`. Let
     an installed commit-message skill word the subject and the body, the
     subject stating the end impact, and word the other sections in the
     same style.
   - Valid markdown; code objects in backticks. Keep the line limits:
     when rewrapping, move line breaks only, filling each line as far as
     the limit allows, and never add or remove content.
5. **Agree before committing.** Show the proposed message in a fenced
   code block. Commit only after the user agrees, with exactly the agreed
   text (`git commit -F <file>`). Don't amend, rewrite or push unless
   asked.
