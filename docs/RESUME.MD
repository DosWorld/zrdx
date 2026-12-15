# Resume Point

Project paused on 2026-12-15. To continue: read this file, then
delete it and the "Continue from" line at the end of CLAUDE.md.

## State

- Release in progress: see the badge in the root README.MD.
- No active tasks. bin/ is byte-identical to a fresh build of
  the current sources; the full test set below passed.
- BACKLOG.TXT holds one open item, B39 (trace the old wmake EXEC
  failure). The failure itself is fixed. The user chose to leave
  B39 in the backlog. Start from T104 and T110 in HISTORY.TXT;
  use a scratch copy with the old shared exit stack.
- The last work (T112-T120) is described in HISTORY.TXT.
- The project is not under version control. Make a copy of the
  tree before applying changes.
- All tests ran in DOSBox-X and QEMU only, not on real hardware
  and not on Windows.

## Where Things Are

- Build, environment variables, full test set, release number:
  [`BUILD.MD`](BUILD.MD).
- Win32 layer and the reserved `GetModuleHandleA("DPMI?")` name:
  [`WIN32.MD`](WIN32.MD). `.DL` libraries: [`DL.MD`](DL.MD).
- Native DPMI host: [`D09ABI.MD`](D09ABI.MD).
- Formatting rules and their exceptions: the last section of
  [`README.MD`](README.MD).

## Way of Working

1. Investigate, write a plan, get the user's approval, then put
   the tasks into BACKLOG.TXT. Findings that are not fixed at
   once go into the backlog, however small they are.
2. An agent (Sonnet) implements in a scratch copy of the tree
   and delivers a patch; it never edits the checkout, the
   backlog or the history.
3. Review the patch, apply it, run the full test set, then
   refresh bin/ from the CHECK.PY work tree (bin/ there, the
   *.DL files from its win32/; not stub-pe.sav).
4. Move the tasks to HISTORY.TXT. Changes that users see also
   get an entry at the top of the root history.txt.
5. Call `~/bin/say.cmd "<text in Russian>"` when approval is
   needed, for a question and when a task is done.

## Pitfalls

- zsh does not split unquoted variables into words: keep runner
  arguments in an array.
- After editing BACKLOG.TXT by script check that the header
  "Discovered Items / Side Backlog" is still there.
- SWAPRUN.PY without --fail does not cover the swap error paths:
  always run both forms.
- After editing a wrapped paragraph reflow all of it and check
  the line width again.
