# PPI pull request #459 -- the reply drafted in s549 for the owner (NOT posted; the owner decides and posts, or orders it posted)

The maintainer's two questions (2026-12-08): (1) request changes and our side reworks, or he pulls in / adjusts / we
rebase; (2) one tracking comment with a checkbox per case of `t/ppi_bugs_pcl.t`, requests as bullets, a ping per batch.
The recommendation and its reasons: memory `project_ppi_pr459_maintainer_review`, `s549/PAUSE-s549.md`.

The draft leaves out how the work is produced and how much of it the owner has read: he reviews by hand on his side,
so a sentence on that belongs in the reply, in the owner's own words.

---

Thanks for looking at this, and for saying how you want to review it.

Both ways are fine, and I'd split them by kind. If you'd rather just write something your way (naming, style, test
layout), pull it in and adjust it; I'll rebase the rest onto your master. If you want a different fix rather than a
different spelling, ask and we rework it: every fix here is checked against perl's own behaviour for the case, PPI's
suite, and PCL's test corpus, which parses perl's own t/ and about 30 CPAN distributions through PPI. I'm also glad
to run your master through that after you adjust things and tell you if a case moved.

The first commit is a lot, agreed. If it helps, we can dissolve it so each case arrives together with its fix, or
split the PR into small ones per group. Tell me which shape is easiest for you to read.

The checkbox comment works well for us. The case names in t/ppi_bugs_pcl.t are the keys we track by, so a bullet
under a case is easy to act on. Ping when a batch has piled up and you'll get one comment back listing case -> new
commit. Line comments are fine too where a point is about one line. We work in sessions, so expect answers within
days, not minutes.

One note: the branch will be force-pushed when we rework, so don't base anything on its shas.
