---
name: feedback-sbcl-workarounds-reversible
description: The owner's rule -- UGLY generated code emitted because of a TEMPORARY SBCL bug carries a transpiler flag; good-looking code or a permanent SBCL weakness needs none
metadata:
  type: feedback
---

When PCL emits UGLY code because of a TEMPORARY bug in SBCL (one with a fix coming), that device must be easy to reverse with a transpiler flag (a named `PCL_OPT` entry whose off form is the code as it was) when SBCL is fixed.  A device that leaves the generated code looking good -- at least similar to what is compiled otherwise -- needs no flag, and neither does one for a permanent SBCL weakness.  (The owner, 2026-12-25, session s555; paraphrased.  First stated as "look good OR be reversible"; narrowed the same evening when I had applied it to a device that was neither ugly nor temporary.)

**Why:** an ugly workaround outlives the bug it works around unless it can be switched off and measured without.

**How to apply:** ask BOTH questions before demanding a switch from a batch: is the emitted code uglier (look at the emission, flag on / off), and is the SBCL fault temporary (is a fix reported, on master, in a release)?  Only "yes, yes" needs the flag.  My mistake in s555: I asked s555k for a flag on the lift of `eval {}` / `local` bodies (#6642), whose emission differs by one fact (`:outline-exits t`) and whose SBCL weakness is permanent; it cost one short leg.  State of knowledge on 2026-12-25 (my reading, not upstream's word): only the `compile-file` retention is temporary (Launchpad 2190994, on master, due in SBCL 2.6.12; PCL's `%p-drop-dx-constant-keys` goes when the FLOOR has it); the superlinear compile cost of one large form is treated as permanent (`docs/one-form-design-s553.md` 3.1 and 9).  Related: [[project_product_targets_speed_and_ir]], [[feedback_speed_over_readable_lisp]].
