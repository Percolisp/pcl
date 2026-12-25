---
name: feedback-sbcl-workarounds-reversible
description: The owner's rule for PCL-side answers to SBCL weaknesses (large-code compile cost, memory): look good, or be reversible by a transpiler flag; permanent weaknesses need no switch
metadata:
  type: feedback
---

A PCL-side answer to an SBCL weakness (the compile cost and memory blow-up on large generated code) must EITHER leave the generated code looking good -- at least similar to what is compiled otherwise -- OR be easy to reverse with a transpiler flag (a named `PCL_OPT` entry) when SBCL is fixed.  Where the SBCL weakness is permanent (no fix is coming), no reversal switch is needed.  (The owner, 2026-12-25, session s555; paraphrased.)

**Why:** a workaround written into the emission outlives the bug it works around; without a switch nobody can measure a newer SBCL without it, or take it out.

**How to apply:** when a batch adds an emission or runtime device because of SBCL, the brief asks which kind it is.  A "looks better anyway" change (s555k's `p-comma`, #6883) needs nothing.  A workaround for something upstream may fix gets a named switch whose off form is the code as it was (s555k's `outline-exits`; the proposed `p-chain` is `PCL_OPT=-split-forms`).  State of knowledge on 2026-12-25 (my reading, not upstream's word): only the `compile-file` retention has a fix coming (Launchpad 2190994, on master, due in SBCL 2.6.12; PCL's `%p-drop-dx-constant-keys` goes when the FLOOR has it); the superlinear compile cost of one large form is how the compiler is built -- reports of that family were taken one by one for fifteen years, and s554c's table on 2.6.0 / 2.6.11 / master shows no cure (`docs/one-form-design-s553.md` 3.1 and 9) -- so treat it as permanent for planning.  Related: [[project_product_targets_speed_and_ir]], [[feedback_speed_over_readable_lisp]].
