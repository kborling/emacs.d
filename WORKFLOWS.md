# Daily Workflows

Keys are listed in the README; these are the flows that use them.

## Inbox

1. Capture anywhere: `C-c o c t` (todo, prompted for a deadline), `C-c o c T` (no deadline), `C-c o c n` (note)
   - Deadline shortcuts: `+3` (3 days), `fri` (next Friday), `7-15` (July 15)
2. Process: `C-c o a` → view inbox items, refile with `C-c C-w`

## Notes

1. `C-c o o` — a scratch note: draft in a throwaway buffer
2. `C-c o RET` — file it into org when done

## During a Meeting

1. `C-c o c m` — capture meeting notes (attendees, notes, action items)
2. After the meeting, `C-c o c t` for each action item

## Angular Specific

1. `C-c a TAB` — cycle between component ts/html/scss/spec
2. `C-c a a` — full transient menu
3. `C-c a g` — generate schematic (component, service, etc.)
4. `C-c a n f` — create a new feature with barrel + path alias
5. `C-c a m d` — move directory, auto-update all imports
6. `C-c a S` — convert component to standalone
7. `C-c a R s` — ng serve

## Git Workflow

1. `C-c g` — VC transient (status, diff, log, branch, stash, push)
2. Common flow: `g` (status) → mark files → `c` (commit) → `p` (push)
3. `a` — stage, `x` — unstage, `U` — discard changes (file or vc-dir marks)
4. `F` — fetch only, `f` — pull, `P` — push with edited command
5. `z z` — stash, `B` — blame

## Claude Desktop Import

1. Export data from Claude Desktop (Settings → Export)
2. `C-c l` → `i` — point to the zip file
3. Conversations are then in the history and its search

## Writing Documentation

1. Write in org-mode
2. Export: `C-c o x` — choose markdown, HTML, DOCX, or PDF
3. Or `C-c o P` — pandoc convert (any format to any format)
4. Preview markdown: `C-c C-p` (in markdown-mode)

## Encryption

- `C-c s e` — encrypt a file (saves as .gpg, deletes original)
- `C-c s d` — decrypt a .gpg file

## Theme Switching

- `C-c t h` — pick any installed theme
- `s-t` — cycle themes, `s-T` — toggle dark/light (Emacs, kitty and the wallpaper)
