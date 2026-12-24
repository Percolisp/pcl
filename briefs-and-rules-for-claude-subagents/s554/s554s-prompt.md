# s554s -- THE SBCL REPORT, checked before it is sent (the owner's word, 2026-12-24: do the checks, send NOTHING).  s553c found that `compile-file` keeps the IR of every top-level form that has a dynamic-extent allocation in a loop (an LVAR ends up as a key of the fasl output's EQ table); the draft is `~/pcl-agent-scratch/s553/s553c/sbcl-report.md`.  Your work: (1) is it already known or fixed upstream, (2) does it reproduce on the newest SBCL, (3) the final text, written to be read by SBCL's maintainers.  No file of the repository changes; you write only under `~/pcl-agent-scratch/s554/sbcl/`.  No task IDs.

You are an EXECUTION agent (the current Opus, `claude-opus-5-6` accepted; your model id into `~/pcl-agent-scratch/s554/sbcl/MODEL.txt` first).  You work beside the PCL project (`/home/bernt/pcl`, a Perl -> Common Lisp transpiler; you never edit, stage or commit there).  Perl for every script of yours (no `unless`).

## HARD LIMITS

- **You contact nobody and you post nothing**: no bug form, no mailing list, no account, no comment, no login.  You READ public pages (the tracker, the mailing-list archives, the source repository) and fetch public source.  The owner sends the report, under the owner's name.
- **Nothing that identifies the owner or this project's machine goes into any request or into the report**: no name, no e-mail address, no home-directory path, no host name.  Search queries hold technical terms only.  The report's paths are `/tmp/...` as in the draft.
- Nothing is installed on the system: a newer SBCL is BUILT in `~/pcl-agent-scratch/s554/sbcl/build/` and run from there (`sh make.sh` with the installed SBCL as host, then `sh run-sbcl.sh` -- never `install.sh`).
- The box is busy with other agents' test runs: the build is ONE bounded leg, `~/pcl-agent-scratch/s513/heavy.sh s554s-build leg LOG CMD`, started in the background; the repro runs are light and run directly, one at a time.

## 1. Is it known?  (write what you searched and what you found, with the URLs)

- Launchpad's SBCL tracker (`bugs.launchpad.net/sbcl`): the mechanism's own words -- `fasl-output-eq-table`, `%dynamic-extent-start`, `dynamic-extent` with `compile-file` and memory / heap, `emit-make-load-form` on an LVAR, `fasl-note-handle-for-constant` -- and the symptom's (heap exhaustion or memory growth during `compile-file` of many functions).  Read at least 1886818 ("Memory leak during compilation"), 2032030, 1557590 ("compile exhausts heap but load does not") far enough to say whether each is THIS mechanism, another one, or cannot be told.
- The `sbcl-bugs` and `sbcl-devel` archives for the same words.
- The source's history: clone `https://github.com/sbcl/sbcl` (or the SourceForge git) into the build directory; `git log -S` / `-G` over `src/compiler/ir2tran.lisp`, `src/compiler/dump.lisp` (and wherever `fasl-output-eq-table` and `fasl-note-handle-for-constant` live) for a change after 2.6.0 that touches the lines the draft quotes; read `NEWS` since 2.6.0 for a matching entry.  Say for the CURRENT master: are the quoted lines still there, word for word?

## 2. Does it reproduce on the newest SBCL?

- The installed SBCL first (the draft's numbers: re-run the draft's repro as it is and compare).
- Then the newest RELEASE tag and the master HEAD you cloned (two builds only if they differ in the files of point 1; else one): the repro's output for each, with `(lisp-implementation-version)`.
- Check the draft's CLAIMS, each one, and mark it verified / not verified / wrong: the retention grows with the number of forms and is absent without the declaration; "megabytes per function with larger functions" and "a generated file of a few hundred functions exhausts a 1 GB dynamic space" (reproduce with a function size you choose, or strike the sentence); "after COMPILE-FILE returns everything is freed"; the path from the LVAR to its component (the draft says it was confirmed with `sb-ext:search-roots`: repeat it and keep the output); the workaround (removing the LVAR keys between top-level forms gives fasls of the same length that differ only as two unmodified builds differ) -- find how PCL does it (`grep -rn 'fasl-output-eq-table' /home/bernt/pcl/cl/`) and say in one sentence what it does; do not paste PCL's code into the report.
- Is the repro MINIMAL?  Try to shrink it (does it need the loop, the `reduce`, the `print`; does a single `(let ((l (list 1 2 x))) (declare (dynamic-extent l)) ...)` without `dotimes` show it?) and say exactly which condition makes the LVAR a constant's value -- from the source, not from a guess.  The title must name the true condition.

## 3. The final text

`~/pcl-agent-scratch/s554/sbcl/REPORT-FINAL.md`: the report as the owner will paste it, and above it (outside the part to paste, clearly separated) a short cover note for the owner.

- **The report**: plain text that survives a bug form and a mailing list (no tables, no bold; code indented or fenced).  In this order: a one-line summary that is the title; versions and platform (`sbcl --version`, the architecture, the OS family -- no host name); what happens, in numbers; the repro (complete, runnable with `sbcl --script`, as short as point 2 made it) and its output on each version tested; why it happens, with file names and the quoted lines (say which revision they are quoted from); a possible direction, offered as the maintainers' to judge; the workaround in one sentence.  Every sentence is something you verified or is marked as a reading of the source.  No praise, no apology, no story of how it was found, no claim about anything not measured.  Written for people who know the compiler better than the reporter does: short sentences, their own terms (component, IR1 / IR2, LVAR, constant, fasl dump), nothing explained that they wrote themselves.
- It does not say who or what wrote it and it does not mention this project beyond "a code generator that emits files of many functions" if the context needs it: how the work was produced is a sentence the owner adds in the owner's own words, if at all.
- **The cover note** (for the owner, under 25 lines): KNOWN / NOT FOUND (with what was searched), reproduces on which versions, what you changed against the draft and why, anything you could NOT verify, where such a report is filed (the tracker's form or the `sbcl-bugs` list: what the project's own page says it prefers, with the URL), and whether the second candidate of `docs/one-form-design-s553.md` section 2.2 (the two list-membership spots in constraint propagation: `find-vars`' `pushnew`, `nconc-new`) is still as described on master -- ONE paragraph, no second report written.

## Final message

`REPORT-READY` (or `ALREADY-FIXED: <commit / bug>` or `ALREADY-REPORTED: <bug>` -- then no final text, only the cover note with the evidence); the cover note; the path of the final text; what you could not verify.
