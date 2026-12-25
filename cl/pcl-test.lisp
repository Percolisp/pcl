;;;; Copyright (c) 2025-2026 the PCL authors
;;;; This is free software; you can redistribute it and/or modify it under the
;;;; same terms as the Perl 5 programming language system itself.
;;;; SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

;;; pcl-test.lisp - TAP test framework for PCL
;;;
;;; Provides Perl test.pl compatible functions:
;;; plan, done_testing, ok, is, isnt, like, unlike, cmp_ok,
;;; pass, fail, skip, skip_all, diag, note
;;;
;;; Usage: Load after pcl-runtime.lisp, before test code

(in-package :pcl)

(defvar *tap-indent* ""
  "The subtest indentation of every TAP line (#1576): four spaces per nested
   subtest, put before each line %tap-out writes -- a child's stream is the
   SAME stream, indented, as Test::Builder writes it.")

(defun %tap-indent-lines (text)
  "TEXT with *tap-indent* before every line (a no-op at the top level)."
  (if (or (zerop (length *tap-indent*)) (zerop (length text)))
      text
      (with-output-to-string (o)
        (let ((start 0) (len (length text)))
          (loop while (< start len)
                do (let ((nl (position #\Newline text :start start)))
                     (write-string *tap-indent* o)
                     (write-string text o :start start :end (if nl (1+ nl) len))
                     (setf start (if nl (1+ nl) len))))))))

(defvar *tap-stream* nil
  "Test::More's OWN output stream (#3530): a dup of descriptor 1 taken when a
   package first `use's Test::More / Test::Simple, as Test::Builder dups
   STDOUT at load (`open $Testout, \">&STDOUT\"').  NIL until then -- perl's
   t/test.pl prints to the CURRENT STDOUT (t/io/dup.t re-opens STDOUT and
   expects its `ok' through the re-open), so a file that never imports
   Test::More keeps writing to *standard-output*.")

(defvar *tap-err-stream* nil
  "Test::More's OWN failure stream (#6140): a dup of descriptor 2 taken with
   *tap-stream*, as Test::Builder dups STDERR at load (`open $Testerr,
   \">&STDERR\"').  NIL until then -- perl's t/test.pl writes its diagnostics
   to the CURRENT STDERR.")

(defun %tap-open-stream ()
  "Take the TAP layer's dups of descriptors 1 and 2, once per process (#3530,
   #6140).  Each carries the layers of its handle in force NOW (perl's dup
   inherits the layers of the moment it is taken, not a later binmode) and is
   AUTOFLUSHED, as Test::Builder autoflushes its handles AND the program's
   STDOUT -- which is also set here, so a program line and a TAP line keep
   their order on one descriptor through two streams, and a run with `2>&1'
   keeps perl's order of rows and diagnostics."
  (unless *tap-stream*
    (finish-output *standard-output*)
    (setf *tap-stream*
          (sb-sys:make-fd-stream (sb-posix:dup 1) :output t :buffering :full
                                 :external-format (stream-external-format
                                                   sb-sys:*stdout*)))
    (setf *tap-err-stream*
          (sb-sys:make-fd-stream (sb-posix:dup 2) :output t :buffering :full
                                 :external-format (stream-external-format
                                                   sb-sys:*stderr*)))
    (setf (gethash *tap-stream* *p-autoflush-handles*) t
          (gethash *tap-err-stream* *p-autoflush-handles*) t
          (gethash *standard-output* *p-autoflush-handles*) t)))

;;; ─── THE TWO STREAMS AND THE ONE DECISION POINT (#6140, s548c) ─────────────
;;; perl writes a TAP run to TWO streams (Test2::Formatter::TAP's OUT_STD /
;;; OUT_ERR; t/test.pl's `_diag' is `$TODO ? _print : _print_stderr'): rows,
;;; plans, `Bail out!', `note' and `# Subtest:' to STDOUT; `diag', a failing
;;; row's diagnostics and the ending's `# Looks like ...' lines to STDERR --
;;; to STDOUT again while a TODO is in force.  A line's writer says WHAT it
;;; writes (%tap-out a row, %tap-diag a diagnostic); %tap-stream-for alone
;;; says WHERE.  PCL_TAP_DIAG=stdout (read once per process) is the runners'
;;; switch: every line on the TAP stream, byte for byte as before #6140 (the
;;; board, the sweep and the companion read a failing row's got / expected
;;; from the lines after it, #3241) -- a redirected output is ignored there,
;;; as it was.
(defvar *tap-diag-mode* nil
  "NIL until the first TAP line reads PCL_TAP_DIAG; then :STDERR (unset, empty
   or `stderr': perl's two streams) or :STDOUT (the runners' single stream).")

(defun %tap-diag-mode ()
  (or *tap-diag-mode*
      (let ((v (sb-posix:getenv "PCL_TAP_DIAG")))
        (setf *tap-diag-mode*
              (cond ((or (null v) (string= v "") (string= v "stderr")) :stderr)
                    ((string= v "stdout") :stdout)
                    (t (p-die (format nil "PCL: PCL_TAP_DIAG=~A: the value must be stdout or stderr~%"
                                      v))))))))

;; Defined further down; declared so the text load of this file does not warn.
(declaim (ftype function %current-todo %tap-comment))

(defvar *tap-handles* (vector nil nil nil)
  "The handles a program SET with Test::Builder's output / failure_output /
   todo_output (indices 0 1 2; NIL = the layer's own stream).  Read by
   %tap-stream-for only; written by %tap-handle-method only.")

(defun %tap-stream-for (kind)
  "THE decision point (#6140): the stream, or the handle a program set, that a
   TAP line of KIND goes to.  KIND :OUT -- a row and its name's continuation
   lines, a plan, a skip, `note', `# Subtest:', `Bail out!', PCL's fact lines;
   :DIAG -- `diag', a failing row's diagnostics, the ending's closing lines.
   The second value names the SIDE (Test::Builder's handle): :OUT (output),
   :ERR (failure_output) or :TODO (todo_output)."
  (let ((out (or *tap-stream* *standard-output*)))
    (cond
      ((eq (%tap-diag-mode) :stdout) (values out :out))
      ((eq kind :out) (values (or (svref *tap-handles* 0) out) :out))
      ((not (eq kind :diag))
       (error "PCL internal: %tap-stream-for: a TAP line of kind ~S" kind))
      ((%current-todo) (values (or (svref *tap-handles* 2) out) :todo))
      (t (values (or (svref *tap-handles* 1) *tap-err-stream* *error-output*) :err)))))

(defvar *tap-last-target* nil
  "The target the last TAP line went to (Test2::Formatter::TAP's _LAST_FH);
   NIL = nothing written yet, which reads as the OUTPUT side.")

(defun %tap-failed-header-p (raw)
  "RAW (a line before its subtest indentation) is a `Failed test' header:
   perl's /^#\\s*Failed( \\(TODO\\))? test / (Test2::Formatter::TAP)."
  (and (plusp (length raw))
       (char= (char raw 0) #\#)
       (let ((rest (string-left-trim '(#\Space #\Tab #\Newline #\Return #\Page)
                                     (subseq raw 1))))
         (or (eql 0 (search "Failed test " rest))
             (eql 0 (search "Failed (TODO) test " rest))))))

(defun %tap-harness-gap-p (side target raw)
  "Test2::Formatter::TAP's one stream rule: under HARNESS_ACTIVE a `Failed
   test' header written to the FAILURE side right after a line that went to
   another handle starts with an empty line (the TAP parser's display).  A
   TODO row's lines are on the TODO side and get none; under the switch every
   line is on one side and gets none."
  (and (eq side :err)
       *p-test-builder-used*
       (not (eq target (or *tap-last-target* (values (%tap-stream-for :out)))))
       (%tap-failed-header-p raw)
       (p-true-p (%p-env-read "HARNESS_ACTIVE"))))

(defun %tap-write (kind control args)
  "The ONE writer behind %tap-out and %tap-diag."
  (multiple-value-bind (target side) (%tap-stream-for kind)
    (let* ((raw (apply #'format nil control args))
           (text (if (%tap-harness-gap-p side target raw)
                     (concatenate 'string (string #\Newline) (%tap-indent-lines raw))
                     (%tap-indent-lines raw))))
      (setf *tap-last-target* target)
      (%tap-write-text target text))))

(defun %tap-write-text (target text)
  "Write TEXT to TARGET: the layer's own stream, or a handle the program set."
  (if (streamp target)
      (progn
        (%p-with-wide-upgrade (%p-out-string text target nil))
        (%p-maybe-autoflush target))
      ;; A handle the program set: Test::Builder's _print_to_fh, `local($\,
      ;; $\", $,) = (undef, ' ', '')' and a print (ties, layers, buffering
      ;; its own).
      (let ((fh (%p-out-fh-or-fail target "print")))
        (when fh (%p-write-list fh (list text) nil "print")))))

(defun %tap-diag (control &rest args)
  "A DIAGNOSTIC line (#6140): `diag', a failing row's lines, the ending's."
  (%tap-write :diag control args))

(defun %tap-out (control &rest args)
  "Every TAP line this layer emits, through ONE writer (task #1115).

   Since #1115 STDOUT is a BYTE handle — perl's default — and a test
   DESCRIPTION carries whatever a `use utf8` file wrote into it, so a non-ASCII
   name would signal a stream-encoding-error inside the write and take the
   whole file with it.  perl's own answer is to warn `Wide character in print`
   once and write the string's UTF-8 encoding, which is what %p-out-string
   does, and SILENTLY: a warning would run the PROGRAM's $SIG{__WARN__}, and
   perl-tests/magic.t dies on any warning at all (`sub { die \"Dying on
   warning\", @_ }` at BEGIN), so one wide TAP description ended that whole
   file.  The handler is the backstop for the format directives' own output.
   It replaced 25 direct `format t` calls: one writer, not twenty-five.

   IT HONOURS $| (task #1850).  This writer IS the equivalent of the `print`
   perl's t/test.pl uses, and that harness sets `$| = 1` at its line 22 so a
   test file's TAP is on disk row by row; PCL's stub sets the same flag, and
   before this call the flag had no effect on TAP at all — %p-out-string is a
   bare write-string, so a companion file killed by the runner's timeout kept
   only the rows that happened to have flushed.  Routed through the ONE
   autoflush mechanism rather than an unconditional force-output: with $| off
   the check is a single fixnum read (the table is empty), and with it on the
   behaviour is perl's, not a second policy of our own.

   THE STREAM (#3530): Test::More's own dup of descriptor 1 once a package has
   `use'd Test::More (*tap-stream*), so a program that closes or re-opens
   STDOUT never loses a TAP line; otherwise the current STDOUT, which is what
   perl's t/test.pl prints to -- or the handle a program set with
   Test::Builder->output.  A DIAGNOSTIC is not written here but by %tap-diag,
   to the stream perl writes it to (#6140, %tap-stream-for: STDERR's side by
   default, this stream under PCL_TAP_DIAG=stdout -- the runners' switch)."
  (%tap-write :out control args))

;;; Test state
(defvar *test-count* 0)
(defvar *test-planned* nil)
(defvar *test-no-plan* nil)
;; PID that set the plan: a fork child inherits the exit hook, and must not
;; run the parent's plan-count check when it exits.  The t/test.pl
;; personality's rule; a Test::More program asks *test-original-pid*.
(defvar *test-plan-pid* nil)
;; The process that said `use Test::More' / `use Test::Simple' (#6144):
;; Test::Builder records `Original_Pid' when the builder is made, at that
;; load, and its _ending does nothing in any other process -- a fork child
;; exits with its OWN status and writes no ending, whether or not the parent
;; had a plan yet (a done_testing program has none before its fork).
(defvar *test-original-pid* nil)
(defvar *test-failures* 0)
(defvar *test-ended-early* nil
  "T once skip_all or BAIL_OUT has ended the run: Test::Builder's ending
   says nothing after either (its plan is SKIP; a bail-out is its own end).")
(defvar *test-skipped* 0)
(defvar *test-subtest-depth* 0
  "How many `subtest' bodies are running (#1576).  Inside one, skip_all ends
   the CHILD (throws to pl-subtest), never the program.")
(defvar *test-todo* 0
  "Count of TODO tests (Test::More `local $TODO = ...`).  A failing TODO test is
   an *expected* failure (it does not count toward *test-failures*); an
   unexpectedly-passing TODO test counts as a normal pass.")
(defvar *last-test-name* nil
  "Description of the last assertion that ran. Used by the exit hook for crash
   localization: when a file aborts mid-run, this names the last test that
   completed, so the next assertion (~test *test-count*+1) is the crash site.")
(defvar *test-results* (make-array 0 :adjustable t :fill-pointer 0)
  "Test::Builder's Test_Results (#3495): one entry per row of the CURRENT
   stream, (OK ACTUAL-OK NAME TYPE REASON) as ->details and ->summary report
   them.  A subtest rebinds it (the child keeps its own rows; the parent gets
   the one row %subtest-report writes).  Written ONLY by %test-record-row.")

(defun %test-record-row (pass actual-pass name type reason)
  "Record one row as Test::Builder's details see it: PASS / ACTUAL-PASS are
   generalized booleans (a failing TODO row is ok but not actual_ok), NAME the
   row's display name or NIL, TYPE \"\" / \"todo\" / \"skip\", REASON the TODO
   or skip reason or NIL.  The one place a row is recorded (rule 11)."
  (vector-push-extend (list (if pass 1 0) (if actual-pass 1 0) (or name "")
                            type (or reason ""))
                      *test-results*))

;;; ─── Structured failure log (opt-in via PCL_TEST_LOG_DIR) ───────────────────
;;; When the env var PCL_TEST_LOG_DIR names a directory, `test-ok` appends one
;;; TSV line per FAILING assertion to <dir>/<current-test-file>.fails.tsv:
;;;     file <TAB> num <TAB> description <TAB> got <TAB> expected
;;; This is the queryable failure DB that tools/sweep-diff.pl (regression
;;; watchdog, keyed on file+description) and tools/triage.pl consume.  With the
;;; var unset there is ZERO overhead — normal runs and the Pl/t gate are
;;; unaffected.  Only failures are logged, so a full-sweep DB is small (~fail count).
(defvar *test-log-stream* :unopened
  "Cached output stream for the failure log, or NIL if logging is disabled.")

;; Declared HERE, above its first readers below, so the file compiles clean as
;; a fasl (task #4962): read before its defvar it was an undefined variable to
;; compile-file -- three WARNINGs, and a build that reports failure.
(defvar *current-test-file* nil
  "Basename (e.g. \"tr.t\") of the perl-tests file being run; set per-file by the
   sweep / tools/runt so the skip-registry can be consulted.")

(defun %test-log-clean (s)
  "Make S safe for one TSV field: stringify and collapse tab/newline to space."
  (let ((str (if (stringp s) s (princ-to-string s))))
    (substitute #\Space #\Tab (substitute #\Space #\Newline str))))

(defun %test-log-stream ()
  "Return the failure-log stream (opening it lazily from PCL_TEST_LOG_DIR), or NIL.
   The failure log is a diagnostic side-channel: a failure to open it (e.g. the
   directory does not exist after a test `chdir`d, or PCL_TEST_LOG_DIR was relative)
   must NEVER crash the test run.  We ensure the directory exists and swallow any
   error, leaving *test-log-stream* = NIL (logging silently disabled for this file)."
  (when (eq *test-log-stream* :unopened)
    (let ((dir (sb-ext:posix-getenv "PCL_TEST_LOG_DIR")))
      (setf *test-log-stream*
            (if (and dir (plusp (length dir)) *current-test-file*)
                (ignore-errors
                  (let ((path (merge-pathnames
                               (concatenate 'string *current-test-file* ".fails.tsv")
                               (concatenate 'string dir "/"))))
                    (ensure-directories-exist path)
                    (open path :direction :output
                          :if-exists :supersede :if-does-not-exist :create)))
                nil))))
  *test-log-stream*)

(defun %test-log-failure (num name diag)
  "Append one TSV failure line to the structured log, if enabled."
  (let ((stream (%test-log-stream)))
    (when stream
      (let ((got "") (expected ""))
        (dolist (d diag)
          (let ((ds (if (stringp d) d (princ-to-string d))))
            (cond
              ((nth-value 0 (ppcre:scan "(?i)got:" ds))
               (setf got (ppcre:regex-replace "(?i).*?got:\\s*" ds "")))
              ((nth-value 0 (ppcre:scan "(?i)expected" ds))
               (setf expected (ppcre:regex-replace "(?i).*?expected[^:]*:\\s*" ds ""))))))
        (format stream "~A~C~A~C~A~C~A~C~A~%"
                (%test-log-clean *current-test-file*) #\Tab
                num #\Tab
                (%test-log-clean (or (test-display-value name) "")) #\Tab
                (%test-log-clean got) #\Tab
                (%test-log-clean expected))
        (force-output stream)))))

;;; ─── Declarative skip-registry ──────────────────────────────────────────────
;;; Instead of hand-editing perl-tests/*.t to disable not-supported tests, we keep
;;; an external registry (cl/skip-registry.lisp) keyed by test-file basename and a
;;; regex on the test DESCRIPTION (robust to TAP-number shifts).  A registry entry
;;; ONLY converts a FAILING assertion into a real TAP `# skip`; an entry whose test
;;; unexpectedly PASSES is flagged stale (so accidental real fixes surface).  The
;;; underlying assertion still runs — nothing is weakened (CLAUDE.md principle 5).
(defvar *skip-registry* (make-hash-table :test 'equal)
  "basename string -> list of (scanner category reason raw-pattern) entries.")

(defun %register-skips (basename entries)
  "Implementation of REGISTER-SKIPS.  Each ENTRY is (MATCHER CATEGORY REASON), where
   MATCHER is a DESCRIPTION-REGEX (string — preferred, number-shift-robust) OR an exact
   test NUMBER (integer — fallback for tests with no description)."
  (setf (gethash basename *skip-registry*)
        (append (gethash basename *skip-registry*)
                (loop for (pat cat reason) in entries
                      collect (list (if (integerp pat) pat (ppcre:create-scanner pat))
                                    cat reason pat)))))

(defmacro register-skips (basename &rest entries)
  "Register not-supported test skips for BASENAME.  Each ENTRY is an unquoted list
   (MATCHER CATEGORY-KEYWORD REASON-STRING) — MATCHER is a description-regex string or an
   exact test-number integer (for unnamed tests)."
  `(%register-skips ,basename ',entries))

;;; THE ONE DOOR by which this layer's names leave :pcl (#7441).  A program may
;;; load the layer LATE (a string eval's `use Test::Pod', a run-time require),
;;; when a user package already holds its OWN symbol of a name exported here --
;;; a sub an import, a glob assignment or `sub' gave it, or a call the reader
;;; met -- and a bare EXPORT dies there of SBCL's name conflict.  In perl the
;;; load of Test::More touches no other package, so the package keeps its own
;;; symbol: it is SHADOWED first, the calls already compiled still name it, and
;;; only an import INTO that package re-points it (%test-more-rewin-exports).
;;; Never write a bare EXPORT below (guard: Pl/t/method-name-clash-01.t).
(defun %tap-export (names)
  "Export NAMES (symbols) from :pcl; a package using :pcl keeps the symbols of
   those names it already has.  A conflict left over -- a name the package
   inherits from a third package -- is a one-line die naming the sub."
  (dolist (pkg (package-used-by-list :pcl))
    (dolist (sym names)
      (multiple-value-bind (own status) (find-symbol (symbol-name sym) pkg)
        (when (and (member status '(:internal :external))
                   (not (eq own sym)))
          (shadow (list (symbol-name sym)) pkg)))))
  (dolist (sym names)                    ; nobody has it yet (#7011)
    (setf (get sym '%tap-holders) (get sym '%tap-holders)))
  (handler-case (export names :pcl)
    (sb-ext:name-conflict (c)
      (p-die (format nil "PCL: Test::More's sub ~A conflicts with another sub ~
                          of that name in package ~A"
                     (%pcl-invert-case
                      (subseq (symbol-name (first (sb-ext:name-conflict-symbols c))) 3))
                     (package-name (package-error-package c)))))))

;;; THE TAP API: one list, exported AND registered as DEFINED subs (these were
;;; two copies of one list that had to agree; #1576 routed them through one).
;;; Registered so Perl-level `defined &is' introspection reports them —
;;; test.pl's real-perl fallback (used when a test fork+execs a real perl
;;; child that requires './test.pl') keys on `unless (defined &main::is)' to
;;; decide whether to eval its own bodies.  (%test-more-stash-install's list
;;; is a different thing: perl's @Test::More::EXPORT, by perl name.)
(defparameter *tap-api*
  '(pl-plan pl-done_testing pl-ok pl-is pl-isnt
    pl-like pl-unlike pl-cmp_ok pl-pass pl-fail
    pl-skip pl-skip_all pl-diag pl-note pl-BAIL_OUT
    pl-eq_array pl-eq_hash pl-eq_set pl-curr_test pl-subtest
    pl-is_deeply pl-use_ok pl-require_ok pl-isa_ok pl-new_ok pl-can_ok pl-explain
    pl-todo_skip))
(%tap-export *tap-api*)
(dolist (s *tap-api*)
  (setf (gethash s *p-declared-subs*) :defined))

;;; curr_test() - provided here (not as a stub in test.pl) so it reads the
;;; real *test-count* counter that pl-ok/pl-is/etc. maintain.
(defun pl-curr_test (&optional n)
  "Perl curr_test() - get or set the current test number."
  (when n (setf *test-count* (1- (to-number n))))
  (make-p-box (1+ *test-count*)))

;;; Helper: unbox a value for display
(defun test-display-value (x)
  (cond
    ((null x) nil)
    ((stringp x) x)
    ;; the DEFINED test perl's `defined $name' makes: an unset element handed on
    ;; (`$tb->ok($ok, $_[1])') is no name, not an empty one
    ((p-box-p x) (if (%pcl-definedp x) (to-string x) nil))
    ((eq x *p-undef*) nil)
    ;; A RAW host value (a bare function, hash-table, struct, …) reaches here
    ;; whenever an argument arrives unboxed — is_deeply(sub{}, sub{}) is the
    ;; live case.  Show it the way PERL sees it (CODE(0x…)), not the way SBCL
    ;; prints it: the old `(t x)` arm published `#<function (lambda …) {B80…}>`
    ;; into a TAP diagnostic.
    (t (to-string x))))

;;; Helper: format a value for display
(defun test-quote-value (x)
  (let ((v (test-display-value x)))
    (if (null v)
        "undef"
        (format nil "'~A'" v))))

;;; Helper: comment lines
(defun test-comment (&rest args)
  (dolist (line (apply #'p-. args))
    (if (and (> (length (to-string line)) 0)
             (char= (char (to-string line) 0) #\#))
        (%tap-out "~A~%" line)
        (%tap-out "# ~A~%" line))))

;;; skip_all(reason)
;;; Defined BEFORE pl-plan: `plan(skip_all => …)` calls it (perl's t/test.pl
;;; does the same), and a forward reference would be a load-time style-warning.
(defun pl-skip_all (&optional reason)
  (when (plusp *test-subtest-depth*)
    (throw '%subtest-skip-all (if reason (to-string (unbox reason)) "")))
  (setf *test-ended-early* t)
  ;; Test::More writes the directive `# SKIP', perl's t/test.pl `# Skip'.
  (if reason
      (%tap-out "1..0 # ~:[Skip~;SKIP~] ~A~%" *p-test-builder-used* reason)
      (%tap-out "1..0~%"))
  (sb-ext:exit :code 0))

;;; A Test::More function is a perl SUB, so its argument LIST flattens: `f(@a)`
;;; hands it @a's elements.  These are CL functions, and the call site passes an
;;; array argument as the raw vector (the callee flattens, as a p-sub's body
;;; builds @_), so every list-taking one asks this -- the same spreading
;;; p-flatten-args does for a p-sub, never a second rule (rule 11).  Answers
;;; the unboxed values, as a list.
(defun %test-flat-values (args)
  (mapcar #'unbox (coerce (p-flatten-args args) 'list)))

;;; THE PLAN COUNT enters the layer HERE and nowhere else (#6860): the perl value
;;; -- `qw(tests 6)` hands the STRING "6" -- becomes an integer, so the END
;;; checks can compare it.  Test::Builder refuses what is no count
;;; (_plan_tests / expected_tests, its texts); perl's t/test.pl checks nothing.
(defun %test-plan-count (v)
  "The integer of the plan count V, dying as Test::Builder does in its
   personality (*p-test-builder-used*)."
  (when *p-test-builder-used*
    (when (not (%pcl-definedp v))
      (p-die "Got an undefined number of tests"))
    (let ((s (to-string v)))
      (when (not (p-true-p s))
        (p-die "You said to run 0 tests"))
      (unless (ppcre:scan "\\A\\+?\\d+\\n?\\z" s)
        (p-die (format nil "Number of tests must be a positive integer.  You gave it '~A'"
                       s)))))
  (values (truncate (to-number v))))

(defun %test-plan-unknown (args)
  "A plan() form nothing knows dies with Test::Builder's text."
  (p-die (format nil "plan() doesn't understand ~{~A~^ ~}"
                 (loop for a in args repeat 2
                       when (%pcl-definedp a) collect (to-string a)))))

;;; plan(N) or plan(tests => N) or plan(skip_all => REASON) or plan('no_plan')
(defun pl-plan (&rest args)
  (when (and *p-test-builder-used* (or *test-planned* *test-no-plan*))
    (p-die "You tried to plan twice"))
  (setf *test-plan-pid* (sb-posix:getpid))
  ;; FLATTEN first, then unbox.  `plan` is a perl SUB in t/test.pl, so its
  ;; argument list flattens like any other: `plan reverse 9` hands perl ONE
  ;; argument, 9.  This is a CL function, so the call site passes the value of
  ;; `(p-reverse 9)` — a one-element vector — straight through, and the form
  ;; dispatch below (which knows a bare count, `tests => N` and `skip_all =>
  ;; …`) had no case for it and DIED, so t/op/select.t produced no TAP at all
  ;; (task #317).  %test-flat-values is the same spreading a p-sub does to
  ;; build @_, so there is no second flattening rule here (rule 11).
  (let ((args (%test-flat-values args)))
    (cond
      ;; plan(N) -- N a number, or its text (`plan $n` with "6" read from a file)
      ((and (= (length args) 1)
            (or (numberp (first args))
                (ppcre:scan "\\A\\d+\\z" (to-string (first args)))))
       (setf *test-planned* (%test-plan-count (first args)))
       (%tap-out "1..~A~%" *test-planned*))
      ;; plan('no_plan')
      ((and (= (length args) 1) (equal (first args) "no_plan"))
       (setf *test-no-plan* t))
      ;; plan(tests => N) / plan(skip_all => REASON)
      ;; perl's t/test.pl: `my %plan = @_; $plan{skip_all} and
      ;; skip_all($plan{skip_all}); $n = $plan{tests};` — skip_all is checked
      ;; FIRST and exits, so the rest of the file never runs.  Without it the
      ;; feature-detection idiom
      ;;     defined &Internals::getcwd or plan skip_all => "no ...";
      ;; fell through and the next line called the missing sub (io/getcwd.t
      ;; reported NOTAP `undef-fn:Internals::pl-getcwd` — a crash where perl
      ;; cleanly skips).  Seven t/ files use this form.
      ((>= (length args) 2)
       (let ((tests-value nil) (skip-reason nil))
         (loop for i from 0 below (length args) by 2
               for key = (nth i args)
               for val = (nth (1+ i) args)
               do (cond ((equal key "tests")    (setf tests-value val))
                        ((equal key "skip_all") (setf skip-reason val))))
         (when skip-reason (pl-skip_all skip-reason))   ; exits
         (unless tests-value
           (%test-plan-unknown args))
         (setf *test-planned* (%test-plan-count tests-value))
         (%tap-out "1..~A~%" *test-planned*)))
      ;; No recognized form.  The plan is the count the whole file is judged
      ;; against, so a silent fall-through here means the run publishes TAP
      ;; nobody can check — exactly the shape task #202 exists to remove.
      (t (%test-plan-unknown args)))))

;;; done_testing() or done_testing(N).  Two personalities, told apart as the
;;; ending is (*p-test-builder-used*): perl's t/test.pl prints `1..N' (the
;;; rows run, or N) unconditionally; Test::Builder prints a plan only when
;;; none was printed -- no plan yet, or no_plan's -- and FAILS a row when a
;;; declared plan disagrees with N (without N: with the rows run).  Probed
;;; 5.40.3 (task #4282 (c)): `use Test::More tests => 2; ok; ok;
;;; done_testing();' prints `1..2' once.  A SECOND done_testing call fails a
;;; row in perl ("done_testing() was already called at F line N"); here it is
;;; silent -- docs/not-supported.md ns-tap-layer-rare.
(defun %test-builder-done-testing (n)
  "Test::Builder::done_testing over the layer's state (see above)."
  (let ((declared (and *test-planned* (not *test-no-plan*)
                       (truncate (to-number *test-planned*))))
        (count (if n (truncate (to-number (unbox n))) *test-count*)))
    (cond
      (declared
       (unless (= count declared)
         (test-ok nil (format nil "planned to run ~A but done_testing() expects ~A"
                              declared count))))
      (t
       (%tap-out "1..~A~%" count)
       (setf *test-planned* count
             *test-no-plan* nil)))))

(defun pl-done_testing (&optional n)
  (if *p-test-builder-used*
      (%test-builder-done-testing n)
      (let ((count (if n (%test-plan-count (unbox n)) *test-count*)))
        (%tap-out "1..~A~%" count)
        (setf *test-planned* count))))

;;; `use Test::More tests => N` — the IMPORT-ARG spelling of the plan.
;;;
;;; Test::More's import IS its plan setter: Test::Builder::Module::import
;;; strips an `import => [...]` export list and hands EVERYTHING ELSE to
;;; plan().  So `use Test::More tests => 23`, `use Test::More 'no_plan'` and
;;; `use Test::More skip_all => "why"` mean exactly the corresponding plan()
;;; call.  PCL used to drop the whole import list (p-use returns as soon as it
;;; recognises a PCL-provided module), so a file that spelled its plan this way
;;; published a TAP stream with no plan line AND no done_testing — one no
;;; harness can judge.  That is the #202 family ("a claim that cannot be
;;; evaluated must say so"), and it hid from our own measurements only because
;;; tools/sweep-perl-tests.pl counts rows itself instead of reading the plan.
;;; Task #275.
;;;
;;; The export list is consumed and ignored: PCL exports the whole TAP API
;;; unconditionally, and letting `import` reach pl-plan would look like an
;;; unknown plan key there.  Anything else unrecognised is pl-plan's to reject
;;; — perl's Test::Builder croaks "'X' is not a valid plan" on it too.
(defun %test-import (import-args)
  "Apply a Test::More import list as a plan.  IMPORT-ARGS is whatever p-use
   was handed: a vector (`use Test::More tests => 2`), a bare string
   (`use Test::More 'no_plan'`), or NIL/empty for a plain `use Test::More`."
  (let ((vals (mapcar #'unbox
                      (cond ((null import-args) nil)
                            ((stringp import-args) (list import-args))
                            ((and (vectorp import-args)
                                  (not (stringp import-args)))
                             (coerce import-args 'list))
                            ((listp import-args) import-args)
                            (t (list import-args)))))
        (plan-args '()))
    (loop while vals
          for a = (pop vals)
          do (if (and (stringp a) (string= a "import"))
                 (pop vals)                       ; the export list — ignored
                 (push a plan-args)))
    (let ((plan-args (nreverse plan-args)))
      (when plan-args
        (apply #'pl-plan plan-args)))))

;;; BAIL_OUT(reason)
(defun pl-BAIL_OUT (reason)
  (%tap-out "Bail out!  ~A~%" reason)
  (setf *test-ended-early* t)
  (sb-ext:exit :code 255))

;;; Core: _ok(pass, name, @diag)
(defun %skip-registry-lookup (name)
  "Return the matching registry entry for the current test under *current-test-file*, or NIL.
   A string matcher is matched against the test description; an integer matcher against the
   current test number (*test-count*, already incremented by test-ok)."
  (let* ((entries (and *current-test-file*
                       (gethash *current-test-file* *skip-registry*)))
         (disp (test-display-value name))
         (str  (and disp (to-string disp))))
    (when entries
      (dolist (e entries)
        (let ((matcher (first e)))
          (when (if (integerp matcher)
                    (= matcher *test-count*)
                    (and str (ppcre:scan matcher str)))
            (return e)))))))

(defun %current-todo ()
  "Return the active Test::More $TODO reason string, or NIL.
   Test files mark known-broken tests with `local $TODO = \"reason\"` (or the
   fully-qualified `local $::TODO`).  Both resolve to the symbol $TODO in package
   main (perl-tests run in main), so reading that symbol's dynamic value here lets
   the harness honor TODO without any codegen change or variable hijacking.
   Generated code is read under (readtable-case :invert), so the interned
   symbol's NAME is the inverted \"$todo\" -- look that up via the same
   %pcl-invert-case transform every runtime name-builder uses (the literal
   \"$TODO\" fallback keeps this correct if the readtable ever reverts).
   When the binding is out of scope the symbol holds its defvar'd undef box,
   which test-undef-p rejects."
  (let* ((pkg (find-package :main))
         (sym (and pkg (or (find-symbol (%pcl-invert-case "$TODO") pkg)
                           (find-symbol "$TODO" pkg)))))
    (when (and sym (boundp sym))
      (let ((v (symbol-value sym)))
        (unless (test-undef-p v)
          (let ((s (to-string v)))
            (when (and (stringp s) (plusp (length s))) s)))))))

;;; ─── THE ROW LINE (#6143, s548c) ───────────────────────────────────────────
;;; In the Test::Builder personality a row is written as Test2::Formatter::TAP
;;; writes it (assert_tap; Test::Builder::Formatter's no_subtest_space), probed
;;; 5.40.3: a NAME holding a newline is split on /\n\r?/ (trailing empty pieces
;;; kept) -- the first piece is the row's name, every further piece its own
;;; `# PIECE' line after the row (and after its directive); a first piece
;;; holding `#', or ending in `\', has every `\' doubled and every `#' written
;;; `\#' (so a harness never reads `# TODO' / `# SKIP' inside a name).  The
;;; one exception is perl's fast path: a PASSING row with no TODO whose name
;;; holds neither a newline nor `#' is written raw, a trailing `\' included.
;;; perl's t/test.pl personality writes the name raw, as before.  Only the
;;; TAP line changes: the failure log and the skip registry read the raw name.
(defun %tap-name-pieces (name)
  "NAME split as perl's split(/\\n\\r?/, NAME, -1): a list of one or more strings."
  (let ((pieces '()) (start 0) (len (length name)))
    (loop for nl = (position #\Newline name :start start)
          while nl
          do (push (subseq name start nl) pieces)
          (setf start (1+ nl))
          (when (and (< start len) (char= (char name start) #\Return))
            (incf start)))
    (push (subseq name start) pieces)
    (nreverse pieces)))

(defun %tap-escape-name (piece)
  "Every `\\' doubled, then every `#' written `\\#'."
  (with-output-to-string (o)
    (loop for c across piece
          do (cond ((char= c #\\) (write-string "\\\\" o))
                   ((char= c #\#) (write-string "\\#" o))
                   (t (write-char c o))))))

(defun %tap-row (verb name directive &optional pass)
  "Write ONE row: `VERB N[ - NAME][DIRECTIVE]' and, in the Test::Builder
   personality, NAME's further lines as `# LINE' lines (see above).  NAME is
   the display string or NIL; DIRECTIVE NIL or its text (` # TODO why')."
  (if (or (null name) (not *p-test-builder-used*))
      (%tap-out "~A ~A~@[ - ~A~]~@[~A~]~%" verb *test-count* name directive)
      (let* ((pieces (%tap-name-pieces name))
             (first (car pieces))
             (fast (and pass (null directive) (null (cdr pieces))
                        (not (find #\# first)))))
        (when (or (find #\# first)
                  (and (not fast) (plusp (length first))
                       (char= (char first (1- (length first))) #\\)))
          (setf first (%tap-escape-name first)))
        (%tap-out "~A ~A - ~A~@[~A~]~%" verb *test-count* first directive)
        (dolist (more (cdr pieces))
          (%tap-out "# ~A~%" more)))))

(defun %tap-skip-reason (reason)
  "A skip / todo_skip REASON as the row prints it: in the Test::Builder
   personality `$why ||= \"\"' and every newline continued as `\\n# '
   (Test::Builder::skip / todo_skip), NIL for an empty one; else the text."
  (if *p-test-builder-used*
      (let ((why (if (and reason (p-true-p reason)) (to-string (unbox reason)) "")))
        (and (plusp (length why))
             (ppcre:regex-replace-all "\\n" why (format nil "~%# "))))
      (and reason (to-string (unbox reason)))))

;;; A FAILING row's diagnostics (#6140): Test::Builder::ok writes `#   Failed
;;; test 'NAME'' and `#   at FILE line N.' (`#   Failed test at FILE line N.'
;;; for a row without a name; `Failed (TODO)' inside a TODO) and then the
;;; assertion's own lines, all as `diag' -- to STDERR, to STDOUT inside a TODO.
;;; FILE and line are its `caller': $Test::Builder::Level frames up from the
;;; statement that called the assertion.  The header and a TODO row's lines are
;;; written only on perl's streams: PCL_TAP_DIAG=stdout keeps the runners' stream
;;; as it was before #6140 (no header; a failing TODO row with no lines).
(defvar *tap-builder-method* nil
  "T while a Test::Builder assertion METHOD runs (%as-builder-method).")

(defmacro %as-builder-method (&body body)
  "BODY as an assertion METHOD of the builder (`$tb->ok', ->is_eq ..).  perl's
   Level counts from the sub that CALLS the method -- Test::More's own `ok' is
   one -- and PCL's Test::More functions have no frame of their own, so only a
   method called by a Perl sub, a test module's, has that frame to skip
   (#6627: the header named the module's line, not its caller's)."
  `(let ((*tap-builder-method* t)) ,@body))

(defun %tap-caller-location ()
  "(values FILE LINE) of the row's caller; LINE NIL when no location was
   recorded (a program built without line tracking)."
  (let* ((lv (%p-symref-scalar-value "Test::Builder::Level"))
         (level (+ (if (%pcl-definedp lv) (truncate (to-number lv)) 1)
                   (if *tap-builder-method* 1 0)))
         (depth (- *pcl-sub-call-depth* (- level 2))))
    (multiple-value-bind (file line)
        (if (or (<= level 1) (< depth 1))
            (values (%p-src-file-name) *p-src-line*)
            (%p-frame-location depth))
      (values file (and (integerp line) (plusp line) line)))))

(defun %tap-failure-diag (name todo diag)
  "The lines after a failing row NAME (the display string or NIL); TODO true
   inside a TODO; DIAG the assertion's own lines."
  (let ((perl-streams (eq (%tap-diag-mode) :stderr)))
    (when (and perl-streams *p-test-builder-used*)
      (multiple-value-bind (file line) (%tap-caller-location)
        (let ((msg (if todo "Failed (TODO)" "Failed")))
          (cond ((null name)
                 (%tap-comment (list (format nil "  ~A test~@[ at ~A line ~A~]."
                                             msg (and line file) line))
                               :diag))
                (t (%tap-comment (list (format nil "  ~A test '~A'" msg name)) :diag)
                   (when line
                     (%tap-diag "#   at ~A line ~A.~%" file line)))))))
    (when (or perl-streams (not todo))
      (dolist (d diag)
        (%tap-diag "# ~A~%" d)))))

(defun test-ok (pass name &rest diag)
  (incf *test-count*)
  ;; Record the last test to run (all paths: pass/fail/skip) for crash localization.
  (setf *last-test-name* (or (test-display-value name) "(unnamed)"))
  ;; TODO: a test run under `local $TODO = ...` is known-broken.  Emit the TAP
  ;; `# TODO` directive; a failure here is *expected* (not counted as a real
  ;; failure or logged), an unexpected pass counts normally.  Checked before the
  ;; skip-registry because TODO is set per-test by the source, not by us.
  (let ((todo (%current-todo)))
    (when todo
      (let ((dn (test-display-value name)))
        (%test-record-row t pass dn "todo" todo)
        (%tap-row (if pass "ok" "not ok") dn (format nil " # TODO ~A" todo) pass)
        (cond
          ((not pass)
           (incf *test-todo*)
           (%tap-failure-diag dn t diag)
           (return-from test-ok nil))
          (t
           (return-from test-ok t))))))
  (let ((entry (%skip-registry-lookup name)))
    ;; Registry says this test is documented not-supported.
    (when entry
      (%test-record-row t pass (test-display-value name)
                        (if pass "" "skip") (and (not pass) (third entry)))
      (cond
        ((not pass)
         ;; Expected failure -> emit a real TAP skip (counts as neither pass nor fail).
         ;; The `[registry]` marker (s486b) makes THIS skip distinguishable from a
         ;; skip the test file asked for itself (EBCDIC, threads, miniperl, ...) at
         ;; the TAP line, independently of the reason text -- which is what lets a
         ;; runner COUNT the rows the registry relabelled.  TAP-legal: a skip
         ;; directive's reason is free text.  Never add a summary line here: a file
         ;; that aborts mid-run never reaches one, and the count would vanish.
         (incf *test-skipped*)
         (%tap-out "ok ~A # skip [registry] ~A~%" *test-count* (third entry))
         (return-from test-ok nil))
        (t
         ;; Unexpectedly passes -> emit ok AND flag the stale registry entry.
         (%tap-row "ok" (test-display-value name) nil t)
         (%tap-out "# REGISTRY-STALE: ~A test ~A now passes; drop skip-registry pattern ~S~%"
                   *current-test-file* *test-count* (fourth entry))
         (return-from test-ok t)))))
  (%test-record-row pass pass (test-display-value name) "" nil)
  (%tap-row (if pass "ok" "not ok") (test-display-value name) nil pass)
  (unless pass
    (incf *test-failures*)
    (%test-log-failure *test-count* name diag)
    (%tap-failure-diag (test-display-value name) nil diag))
  pass)

;;; ok(test, name)
(defun pl-ok (test &optional name)
  (test-ok (p-true-p test) name))

;;; Helper: check if value represents Perl undef
(defun test-undef-p (x)
  ;; Treat boxes with nil value as undef: PCL initializes fresh package variables
  ;; as (make-p-box nil), while Perl sees them as undef.
  (or (null x)
      (eq x *p-undef*)
      (and (p-box-p x)
           (let ((v (p-box-value x)))
             (or (null v) (eq v *p-undef*))))))

;;; Helper: apply scalar context to a value (matches Test::More's $$ prototype behavior).
;;; When Test::More functions like is($$;$) receive an array, Perl forces scalar context,
;;; giving the element count. PCL can't enforce prototypes, so we do it here instead.
;;; A box carrying GET-MAGIC -- a defelem cell (`is($w[0], undef)` with @w
;;; empty hands the lazy argbox of a missing element, task #2860) or a tie
;;; proxy -- is READ ONCE here, the one read perl's `$` slot makes; the raw
;;; slot readers below (test-undef-p) would otherwise see the cell, not undef.
(defun test-to-scalar (x)
  (handler-case
      (let ((is-vec (and (vectorp x) (not (stringp x)))))
        (cond
          ((and is-vec (adjustable-array-p x)) (make-p-box (length x)))
          ((and (p-box-p x)
                (let ((v (p-box-value x)))
                  (or (p-magic-cell-p v) (p-tie-proxy-p v))))
           (unbox x))
          (t x)))
    (error (e)
      (%tap-diag "### test-to-scalar ERROR: ~A~%" e)
      (force-output)
      x)))

;;; is(got, expected, name)
(defun pl-is (got expected &optional name)
  (let* ((got (test-to-scalar got))
         (expected (test-to-scalar expected))
         (pass (cond
                 ((and (test-undef-p got) (test-undef-p expected)) t)
                 ((or (test-undef-p got) (test-undef-p expected)) nil)
                 (t (equal (to-string got) (to-string expected))))))
    (if pass
        (test-ok t name)
        (test-ok nil name
                 (format nil "     got: ~A" (test-quote-value got))
                 (format nil "expected: ~A" (test-quote-value expected))))))

;;; isnt(got, expected, name)
(defun pl-isnt (got expected &optional name)
  (let* ((got (test-to-scalar got))
         (expected (test-to-scalar expected))
         (pass (cond
                 ((and (test-undef-p got) (test-undef-p expected)) nil)
                 ((or (test-undef-p got) (test-undef-p expected)) t)
                 (t (not (equal (to-string got) (to-string expected)))))))
    (if pass
        (test-ok t name)
        (test-ok nil name
                 (format nil "got: ~A" (test-quote-value got))
                 "expected: anything else"))))

;;; ─── The one regex matcher behind like / unlike / cmp_ok '=~' ───────────────
;;; %pcl-create-scanner, NOT raw ppcre:create-scanner — the real match path
;;; carries workarounds a second scanner misses: cl-ppcre's unrestored
;;; extended-mode after an inline (?x:) group, and /xx (task #179), a
;;; PCL-private option cl-ppcre would choke on.  Building a second scanner
;;; here meant `like`/`unlike` judged patterns by different rules than `=~`
;;; did, silently, inside the harness that measures the whole suite.
;;;
;;; A pattern may also arrive as a plain STRING: perl's t/test.pl passes
;;; strings and interpolates them as patterns (`$got =~ /$expected/`), so the
;;; harness must too.  Test::More reads a string pattern DIFFERENTLY
;;; (Test::Builder::maybe_regex, #3436, which supersedes the s331 one-reading
;;; ruling for Test::More): `"/RE/flags"` and `"m<d>RE<d>flags"` are that
;;; regex, anything else is "doesn't look much like a regex to me" -- a
;;; failed row.  The two callers are told apart by the IMPORT, as perl tells
;;; them apart by which `like' the caller's stash holds: a package that `use'd
;;; Test::More (%test-module-imported) gets Test::More's reading, every
;;; other caller (perl-tests/t/test.pl's `require'rs) keeps test.pl's.  See
;;; docs/tap-assertion-audit.md §like-string-patterns.
(defvar *test-more-importers* (make-hash-table :test 'eq :weakness :key)
  "The CL packages a `use Test::More' / `use Test::Simple' imported into
   (#3436): their `like'/`unlike' calls read a string pattern as Test::More
   does.  Keyed by package object; written only by %test-module-imported.")

(defvar *test-builder-exported-to* nil
  "Test::Builder's Exported_To: a Perl package name, or NIL (undef) --
   ->exported_to (#4186) reads and writes it.")

(defun %test-module-imported (module-name pkg)
  "p-use's hook: MODULE-NAME (one PCL provides) was imported into PKG, a CL
   package.  Test::More and Test::Simple make PKG a Test::More caller (#3436)."
  (when (and pkg (member module-name '("Test::More" "Test::Simple")
                         :test #'string=))
    (unless *test-original-pid*
      (setf *test-original-pid* (sb-posix:getpid)))
    (%tap-open-stream)
    ;; Test::Builder::Module::import: `$tb->exported_to($caller)' (#4186).
    (setf *test-builder-exported-to* (pcl-pkg-perl-name pkg))
    ;; ... and Exporter's glob assignment: the import re-wins a shadowed name.
    (%test-more-rewin-exports pkg module-name)
    (setf (gethash pkg *test-more-importers*) t)))

(defun %test-more-caller-p ()
  "Is the calling Perl package one that imported Test::More (#3436)?"
  (and (plusp (hash-table-count *test-more-importers*))
       (let ((p (%pcl-find-package (to-string *pcl-current-package*))))
         (and p (gethash p *test-more-importers*)))))

(defun %test-more-maybe-regex (text)
  "Test::Builder::maybe_regex on a STRING pattern: (values PATTERN MODS) for
   `/RE/flags' or `m<d>RE<d>flags' (the same delimiter twice -- `m{RE}' is
   NOT a regex there, probed), else NIL."
  (multiple-value-bind (m regs)
      (ppcre:scan-to-strings "(?s)\\A/(.*)/(\\w*)\\z" text)
    (when m (return-from %test-more-maybe-regex (values (aref regs 0) (aref regs 1)))))
  (multiple-value-bind (m regs)
      (ppcre:scan-to-strings "(?s)\\Am([^\\w\\s])(.+)\\1(\\w*)\\z" text)
    (when m (values (aref regs 1) (aref regs 2)))))
(defun %test-regex-pattern-text (regex)
  "The pattern text of REGEX (a qr// match object or a plain pattern string)."
  (let ((rx (unbox regex)))
    (if (p-regex-match-p rx) (p-regex-match-pattern rx) (to-string regex))))

(defun %test-regex-match-p (got-str regex &optional tm-pattern tm-mods)
  "T/NIL: does GOT-STR match REGEX?  SIGNALS whatever the scanner signals —
   the CALLER must decide what an unusable pattern means, because silently
   turning a scanner error into a verdict is how `unlike` became an assertion
   that could not fail (task #202).  TM-PATTERN / TM-MODS: a Test::More
   string pattern already read by %test-more-maybe-regex (#3436)."
  (let ((rx (unbox regex)))
    (cond
      ((p-regex-match-p rx)
       (let ((scanner (%pcl-create-scanner
                       (p-regex-match-pattern rx)
                       (build-ppcre-options (p-regex-match-modifiers rx)))))
         (if (ppcre:scan scanner got-str) t nil)))
      (tm-pattern
       (let ((scanner (%pcl-create-scanner
                       tm-pattern
                       (build-ppcre-options (parse-regex-modifiers tm-mods)))))
         (if (ppcre:scan scanner got-str) t nil)))
      (t (if (ppcre:scan (to-string regex) got-str) t nil)))))

(defun %test-like (got regex name negated &optional builder)
  "Body of like (NEGATED nil) and unlike (NEGATED t) — one matcher, one
   error policy: an unusable pattern is NOT a verdict in either direction.
   BUILDER: called as Test::Builder's own ->like / ->unlike, which reads a
   string pattern through maybe_regex whoever the caller is."
  (let* ((got (test-to-scalar got))
         (got-str (if got (to-string got) ""))
         (pattern (%test-regex-pattern-text regex))
         (tm (and (not (p-regex-match-p (unbox regex)))
                  (or builder (%test-more-caller-p))))
         (err nil))
    (multiple-value-bind (tm-pattern tm-mods)
        (if tm (%test-more-maybe-regex pattern) (values nil nil))
      ;; Test::More: a string that is not `/RE/' or `m<d>RE<d>' is not a
      ;; pattern at all -- a failed row naming why, in either direction.
      (when (and tm (null tm-pattern))
        (return-from %test-like
          (test-ok nil name
                   (format nil "    ~A doesn't look much like a regex to me."
                           (test-quote-value pattern)))))
      (%test-like-verdict got pattern name negated
                          (handler-case (%test-regex-match-p got-str regex
                                                             tm-pattern tm-mods)
                            (error (e) (setf err e) nil))
                          err))))

(defun %test-like-verdict (got pattern name negated matched err)
  "The row %test-like reports, once the match is known (or ERR says why not)."
  (cond
    ;; The claim could not be CHECKED.  Report `not ok` naming the reason:
    ;; never a pass (`unlike`'s old (error () t) arm made every typo'd
    ;; pattern an unfalsifiable assertion), and never a die (which would
    ;; cost the file every row after this one).
    (err (test-ok nil name
                  (format nil "     got: ~A" (test-quote-value got))
                  (format nil "expected: usable regex ~A" (test-quote-value pattern))
                  (format nil "    Unusable regex: ~A" err)))
    ((if negated (not matched) matched) (test-ok t name))
    (negated (test-ok nil name
                      (format nil "                      got: ~A" (test-quote-value got))
                      (format nil "expected NOT to match: ~A" pattern)))
    (t (test-ok nil name
                (format nil "                  got: ~A" (test-quote-value got))
                (format nil "expected to match: ~A" pattern)))))

;;; like(got, regex, name)
(defun pl-like (got regex &optional name)
  (%test-like got regex name nil))

;;; unlike(got, regex, name)
(defun pl-unlike (got regex &optional name)
  (%test-like got regex name t))

;;; cmp_ok(got, op, expected, name)
;;;
;;; Test::More evaluates `$got $op $expect` in a string eval, so its operator
;;; set is whatever perl parses.  Ours is a dispatch, i.e. a CLOSED set — and
;;; a closed set needs a loud last arm (CLAUDE.md rule 12).  The old `(t nil)`
;;; arm printed a comment and then reported a FAILURE, so `cmp_ok(1,'<=>',2)`
;;; and `cmp_ok($s,'=~',qr/x/)` — both perfectly ordinary perl — were published
;;; as test failures.  Those four operators are implemented below; anything
;;; still unhandled reports `not ok` NAMING the operator, which is loud, cannot
;;; be mistaken for a pass, and keeps the rest of the file's rows alive.
(defun %test-num-compare (got expected fn)
  "FN applied to the numifications of GOT and EXPECTED, with perl's NaN rule:
   a NaN operand makes every ORDERED comparison false (!= is its own case)."
  (let ((n1 (to-number got)) (n2 (to-number expected)))
    (if (or (%pcl-nan-p n1) (%pcl-nan-p n2)) nil (funcall fn n1 n2))))

(defun %test-cmp-ok (got op expected)
  "The verdict of `GOT OP EXPECTED`.  Second value NIL means the verdict is
   real; a STRING means the claim could not be evaluated and names why."
  (cond
    ((equal op "==")  (%test-num-compare got expected #'=))
    ((equal op "!=")  (let ((n1 (to-number got)) (n2 (to-number expected)))
                        (if (or (%pcl-nan-p n1) (%pcl-nan-p n2)) t (/= n1 n2))))
    ((equal op "<")   (%test-num-compare got expected #'<))
    ((equal op ">")   (%test-num-compare got expected #'>))
    ((equal op "<=")  (%test-num-compare got expected #'<=))
    ((equal op ">=")  (%test-num-compare got expected #'>=))
    ;; <=> and cmp yield -1/0/1, so the TRUTH of the comparison is "unequal";
    ;; <=> on a NaN operand yields undef, which is false.
    ((equal op "<=>") (let ((n1 (to-number got)) (n2 (to-number expected)))
                        (if (or (%pcl-nan-p n1) (%pcl-nan-p n2)) nil (/= n1 n2))))
    ((equal op "cmp") (not (equal (to-string got) (to-string expected))))
    ((equal op "eq")  (equal (to-string got) (to-string expected)))
    ((equal op "ne")  (not (equal (to-string got) (to-string expected))))
    ((equal op "lt")  (and (string< (to-string got) (to-string expected)) t))
    ((equal op "gt")  (and (string> (to-string got) (to-string expected)) t))
    ((equal op "le")  (and (string<= (to-string got) (to-string expected)) t))
    ((equal op "ge")  (and (string>= (to-string got) (to-string expected)) t))
    ((or (equal op "=~") (equal op "!~"))
     (handler-case (let ((m (%test-regex-match-p (to-string got) expected)))
                     (if (equal op "=~") m (not m)))
       (error (e) (values nil (format nil "Unusable regex: ~A" e)))))
    (t (values nil (format nil "cmp_ok() cannot evaluate the operator '~A'" op)))))

(defun pl-cmp_ok (got op expected &optional name)
  (let* ((got (test-to-scalar got))
         (expected (test-to-scalar expected))
         (op (to-string (unbox op))))
    (multiple-value-bind (pass problem) (%test-cmp-ok got op expected)
      (if (and pass (not problem))
          (test-ok t name)
          (apply #'test-ok nil name
                 (format nil "     got: ~A" (test-quote-value got))
                 (format nil "expected: ~A ~A" op (test-quote-value expected))
                 (when problem (list (format nil "    ~A" problem))))))))

;;; eq_array(\@a, \@b) - compare two array refs for element-wise equality
(defun pl-eq_array (a b)
  (let ((av (if (p-box-p a) (p-box-value a) a))
        (bv (if (p-box-p b) (p-box-value b) b)))
    (let ((av (if (vectorp av) av (make-array 0)))
          (bv (if (vectorp bv) bv (make-array 0))))
      (when (= (length av) (length bv))
        (every (lambda (x y)
                 (equal (to-string x) (to-string y)))
               av bv)))))


;;; is_deeply's walk state (Test::More's @Data_Stack and %Refs_Seen; the walk
;;; itself is %test-deep-check below).  Declared here, before eq_set binds them.
(defvar *test-deep-stack* nil
  "Test::More's @Data_Stack, NEWEST FIRST: one (TYPE IDX V1 V2) frame per
   level of the walk that has not (yet) compared equal.")
(defvar *test-deep-seen* nil
  "Test::More's %Refs_Seen as an alist (\"$e1\" . \"$e2\"), rebound at every
   level -- perl's `local %Refs_Seen = %Refs_Seen', a stack, so one
   reference met twice side by side ([\\$a, \\$a]) is not a cycle.")
(defvar *test-dne* (make-symbol "DOES-NOT-EXIST")
  "Test::More's $DNE: the element / key one side does not have.")

;;; eq_set(\@a, \@b) (#3432) -- Test::More's, which IS eq_array over two
;;; normalised copies: each array's REFERENCES first, in their own order, then
;;; its non-references sorted as strings (`[grep(ref, @$a), sort(grep(!ref,
;;; @$a))]`), compared by Test::More's eq_array -- a DEEP compare
;;; (test-deeply-equal, is_deeply's), so [[1],[2]] vs [[2],[1]] is false and
;;; [[1],[2]] vs a fresh [[1],[2]] is true.  Duplicates count; a length
;;; mismatch is 0.  The operands are dereferenced as perl's strict
;;; `@$a1' does (p-cast-@ :strict): a non-reference dies with perl's message.
(defun %test-set-normal (arr)
  (let ((refs '()) (plain '()))
    (loop for e across arr
          do (if (and (p-box-p e) (p-box-is-ref e))
                 (push e refs)
                 (push e plain)))
    (concatenate 'vector (nreverse refs)
                 (sort (coerce plain 'vector) #'string<
                       :key (lambda (x) (if (test-undef-p x) "" (to-string x)))))))

(defun pl-eq_set (a b)
  (let ((av (p-cast-@ a :strict))
        (bv (p-cast-@ b :strict)))
    (if (and (= (length av) (length bv))
             (let ((*test-deep-stack* nil) (*test-deep-seen* nil))
               (%test-deep-arrays (%test-set-normal av) (%test-set-normal bv))))
        1
        0)))

;;; ----- Test::More structural / module asserts (for CPAN module test suites) -----

;;; Test::More's _unoverload_str (task #3553): an OBJECT whose class has a
;;; '""' overload (overload::Method, so inherited counts and a 0+ / bool
;;; overload does not) takes part in a comparison as its STRING.  is_deeply
;;; applies it to both operands at the top and again at every level of
;;; _deep_check, so `is_deeply([$path_obj], ['base/a'])` is ok and so is
;;; `is_deeply($obj, 'x')` (probed 5.40.3's Test::More).
(defun %test-unoverload-str (x)
  (if (and (p-box-p x) (p-find-overload x "\"\""))
      (to-string x)
      x))

;;; ─── is_deeply's comparison: Test::More's _deep_check, ported (#6157) ─────
;;; perl's Test::More (1.302199, probed 5.40.3) compares two references by the
;;; TYPE of what they point at (_type: HASH / ARRAY / CODE / GLOB / Regexp, a
;;; plain scalar, a ref-to-ref, an LVALUE and a VSTRING all SCALAR) and NEVER
;;; by their class: bless({a => 1}, 'X') is_deeply {a => 1}, and so do two
;;; objects of different classes holding equal data.  At every level it first
;;; applies _unoverload_str (%test-unoverload-str); then a pair is equal when
;;; both are undef, or both are references / both are not and `eq' says so (for
;;; two references: one referent).  Two different non-references, or referents
;;; of different types, differ.  Arrays compare element by element to the
;;; longer one's end, hashes key by key over the bigger one's keys (the side
;;; that lacks one holds $DNE, `Does not exist'); a scalar reference compares
;;; its referent.  A reference met again on the way down (%Refs_Seen) ends a
;;; cycle.  The frames left on @Data_Stack when the walk fails are the path to
;;; the first difference, which _format_stack prints (%test-deep-diag).  The
;;; containers are read through the perl-level accessors (keys, exists, the
;;; element readers), so a blessed hash's class key is never a key and a tied
;;; hash / array answers through its tie.
(defun %test-deep-ref-p (x)
  "perl's `ref X' is true (Test::More's $DNE is a reference too)."
  (or (eq x *test-dne*) (plusp (length (p-ref x)))))

(defun %test-deep-type (x)
  "Test::More's _type: the referent's type class, \"\" for a non-reference."
  (if (or (eq x *test-dne*) (not (%test-deep-ref-p x)))
      ""
      (let ((rt (p-reftype x)))
        (cond ((member rt '("HASH" "ARRAY" "CODE" "GLOB") :test #'string=) rt)
              ((member rt '("SCALAR" "REF" "LVALUE" "VSTRING") :test #'string=)
               "SCALAR")
              ((string= rt "REGEXP") "Regexp")
              (t "")))))

(defun %test-equal-nonrefs (e1 e2)
  "Test::More's _equal_nonrefs: two non-references, both undef or `eq'."
  (cond ((or (%test-deep-ref-p e1) (%test-deep-ref-p e2)) nil)
        ((test-undef-p e1) (test-undef-p e2))
        (t (and (not (test-undef-p e2))
                (string= (to-string e1) (to-string e2))))))

(defun %test-deep-step (type idx v1 v2 n1 n2)
  "Push the frame (TYPE IDX V1 V2), compare N1 with N2, and pop the frame
   again when they agree -- one level of Test::More's walk."
  (push (list type idx v1 v2) *test-deep-stack*)
  (let ((ok (%test-deep-check n1 n2)))
    (when ok (pop *test-deep-stack*))
    ok))

(defun %test-deep-arrays (a1 a2)
  "Test::More's _eq_array over two array containers."
  (or (eq a1 a2)
      (let ((n1 (%p-array-count a1)) (n2 (%p-array-count a2)))
        (loop for i below (max n1 n2)
              for e1 = (if (< i n1) (p-aref a1 i) *test-dne*)
              for e2 = (if (< i n2) (p-aref a2 i) *test-dne*)
              unless (or (%test-equal-nonrefs e1 e2)
                         (%test-deep-step "ARRAY" i e1 e2 e1 e2))
              do (return nil)
              finally (return t)))))

(defun %test-deep-hashes (h1 h2)
  "Test::More's _eq_hash over two hash containers: the keys of the bigger
   one (the second when they are as big)."
  (or (eq h1 h2)
      (let* ((k1 (p-keys h1)) (k2 (p-keys h2))
             (keys (if (> (length k1) (length k2)) k1 k2)))
        (loop for k across keys
              for e1 = (if (%p-exists-p h1 k) (p-gethash h1 k) *test-dne*)
              for e2 = (if (%p-exists-p h2 k) (p-gethash h2 k) *test-dne*)
              unless (or (%test-equal-nonrefs e1 e2)
                         (%test-deep-step "HASH" k e1 e2 e1 e2))
              do (return nil)
              finally (return t)))))

(defun %test-deep-referents (e1 e2)
  "_deep_check's last arm: at least one side is a reference."
  (let* ((s1 (to-string e1))
         (seen (assoc s1 *test-deep-seen* :test #'string=)))
    (when seen
      (return-from %test-deep-referents (string= (cdr seen) (to-string e2))))
    (push (cons s1 (to-string e2)) *test-deep-seen*))
  (let ((type (%test-deep-type e1)))
    (unless (string= type (%test-deep-type e2))
      (setf type "DIFFERENT"))
    (cond
      ((string= type "ARRAY") (%test-deep-arrays (p-cast-@ e1) (p-cast-@ e2)))
      ((string= type "HASH") (%test-deep-hashes (p-cast-% e1) (p-cast-% e2)))
      ((string= type "SCALAR")
       ;; `_deep_check($$e1, $$e2)', each `$$e' read from a scalar holding the
       ;; reference, as Test::More's `my ($e1, $e2) = @_' holds it: p-cast-$
       ;; of a BARE ref-to-ref value peels two levels (`\\1' vs `\\2' walks
       ;; two REF frames in perl).
       (flet ((deref (e) (let ((b (make-p-box nil)))
                           (box-set b e)
                           (p-cast-$ b :rvalue))))
         (%test-deep-step "REF" nil e1 e2 (deref e1) (deref e2))))
      ((plusp (length type))            ; DIFFERENT, CODE, GLOB, Regexp
       (push (list type nil e1 e2) *test-deep-stack*)
       nil)
      (t (p-die (format nil "WHOA! No type in _deep_check~%This should never happen!  Please contact the author immediately!~%"))))))

(defun %test-deep-check (e1 e2)
  "Test::More's _deep_check: T when E1 and E2 are deeply equal; on a
   difference the path to it is left on *test-deep-stack*."
  (let* ((e1 (%test-unoverload-str e1))
         (e2 (%test-unoverload-str e2))
         (*test-deep-seen* *test-deep-seen*)
         (u1 (and (test-undef-p e1) t))
         (u2 (and (test-undef-p e2) t))
         (r1 (%test-deep-ref-p e1))
         (r2 (%test-deep-ref-p e2)))
    (cond
      ((not (eq u1 u2)) nil)
      (u1 t)
      ((not (eq (eq e1 *test-dne*) (eq e2 *test-dne*))) nil)
      ((and (eq r1 r2) (string= (to-string e1) (to-string e2))) t)
      ((not (or r1 r2))
       (push (list "" nil e1 e2) *test-deep-stack*)
       nil)
      (t (%test-deep-referents e1 e2)))))

(defun %test-deep-show (v)
  "_format_stack's rendering of one value."
  (cond ((test-undef-p v) "undef")
        ((eq v *test-dne*) "Does not exist")
        ((%test-deep-ref-p v) (to-string v))
        (t (format nil "'~A'" (to-string v)))))

(defun %test-deep-diag (frames)
  "Test::More's _format_stack over FRAMES (oldest first): the diag lines,
   `Structures begin differing at:' and the two paths with their values."
  (let ((var "$FOO") (did-arrow nil))
    (dolist (f frames)
      (destructuring-bind (type idx &rest vals) f
        (declare (ignore vals))
        (cond ((or (string= type "HASH") (string= type "ARRAY"))
               (unless did-arrow (setf var (concatenate 'string var "->")))
               (setf did-arrow t)
               (setf var (format nil (if (string= type "HASH") "~A{~A}" "~A[~A]")
                                 var (to-string idx))))
              ((string= type "REF") (setf var (format nil "${~A}" var))))))
    (destructuring-bind (v1 v2) (cddr (car (last frames)))
      (let ((text (format nil "Structures begin differing at:~%~A = ~A~%~A = ~A"
                          (ppcre:regex-replace "\\$FOO" var "     $got")
                          (%test-deep-show v1)
                          (ppcre:regex-replace "\\$FOO" var "$expected")
                          (%test-deep-show v2))))
        (mapcar (lambda (line) (concatenate 'string "    " line))
                (ppcre:split "\\n" text))))))

(defun test-deeply-equal (a b)
  "is_deeply's verdict on A and B (Test::More's _deep_check), path discarded."
  (let ((*test-deep-stack* nil) (*test-deep-seen* nil))
    (%test-deep-check a b)))

;;; is_deeply(got, expected, name).  Test::More's is_deeply has NO prototype,
;;; so its argument LIST flattens as a sub's @_ does (%test-flat-values' rule,
;;; without the unbox: a reference stays the reference): `is_deeply($g, $w,
;;; Dumper($x))` names the row with Dumper's text, where the list value
;;; arrived whole and named it ARRAY(0x..) (#5882, s545b).  Two or three
;;; arguments, else Test::More's own complaint on STDERR and a failing row
;;; (probed 5.40.3: `is_deeply(1, 1, f())` with f returning two elements).
(defun pl-is_deeply (&rest args)
  (let* ((flat (coerce (p-flatten-args args) 'list))
         (n (length flat)))
    (if (not (<= 2 n 3))
        (progn
          (%p-diag "is_deeply() takes two or three args, you gave ~D.~%~
                    This usually means you passed an array or hash instead ~%~
                    of a reference to it~%"
                   n)
          (test-ok nil nil))
        (destructuring-bind (got expected &optional name) flat
          ;; Test::More's is_deeply: two non-references are is_eq's (`is');
          ;; a reference against a non-reference fails at the top; two
          ;; references are walked (#6157).
          (let* ((got (%test-unoverload-str got))
                 (expected (%test-unoverload-str expected))
                 (r1 (%test-deep-ref-p got))
                 (r2 (%test-deep-ref-p expected)))
            (cond
              ((not (or r1 r2)) (pl-is got expected name))
              ((not (eq r1 r2))
               (apply #'test-ok nil name
                      (%test-deep-diag (list (list "" nil got expected)))))
              (t (let ((*test-deep-stack* nil) (*test-deep-seen* nil))
                   (if (%test-deep-check got expected)
                       (test-ok t name)
                       (apply #'test-ok nil name
                              (%test-deep-diag (reverse *test-deep-stack*))))))))))))

;;; use_ok(module, ...) / require_ok(module) — these must ACTUALLY load the
;;; module; nothing else in the pipeline does.  The transpiler resolves a
;;; LITERAL `use Foo` at compile time, but `use_ok('Foo')` is an ordinary
;;; funcall it never sees (nothing under Pl/ mentions either name), so the old
;;; "already loaded, report success" shortcut was a silent lie: every
;;; require_ok/use_ok in every suite passed while the module stayed unloaded,
;;; and each later row that used it failed with no visible cause.  Found via
;;; Capture-Tiny's 01-Capture-Tiny.t, where require_ok said ok and the eight
;;; can_ok rows behind it all said "method(s) not found" (task #199).
(defun %test-load-module (name &key import-args (do-import t))
  "Load NAME as `use`/`require` would.  A path-ish NAME ('t/lib/Foo.pm') goes
   through p-require-file, a bareword through p-use — matching Test::More,
   which accepts both."
  (if (or (find #\/ name) (and (> (length name) 3)
                               (string= ".pm" name :start2 (- (length name) 3))))
      (p-require-file name)
      (p-use name :import-args import-args :do-import do-import
             :into *pcl-current-package*)))

(defun pl-use_ok (module &rest args)
  (let* ((name (to-string (unbox module)))
         (vals (%test-flat-values args))
         ;; Test::More: a lone numeric argument is a VERSION, not an import
         ;; list — `use_ok('Foo', 1.23)` means `use Foo 1.23;`, which imports
         ;; the defaults.  PCL does not verify module versions anywhere, so
         ;; this only picks the right import shape.
         (version-p (and (= (length vals) 1)
                         (let ((s (to-string (first vals))))
                           (and (plusp (length s))
                                (every (lambda (c) (or (digit-char-p c) (char= c #\.)))
                                       s)))))
         ;; Test::More's description is "use $module;" for EVERY form — the
         ;; import list and the version never appear in it.  Descriptions are
         ;; join keys here (skip-registry, tools/sweep-diff.pl), so a prettier
         ;; text is a different row (ruled s329, fable-answers-s328.md §3).
         (desc (format nil "use ~A;" name)))
    (handler-case
        (progn (%test-load-module name
                                  :import-args (if (or version-p (null vals))
                                                   :default
                                                   (coerce vals 'vector)))
               (test-ok t desc))
      (error (e)
        (test-ok nil desc
                 (format nil "    Tried to use '~A'." name)
                 (format nil "    Error:  ~A" e))))))

(defun pl-require_ok (module)
  (let* ((name (to-string (unbox module)))
         (desc (format nil "require ~A;" name)))
    (handler-case
        (progn (%test-load-module name :do-import nil) (test-ok t desc))
      (error (e)
        (test-ok nil desc
                 (format nil "    Tried to require '~A'." name)
                 (format nil "    Error:  ~A" e))))))

;;; isa_ok(object, class, [name])
;;;
;;; The DEFAULT description is Test::More's, which names what the thing is —
;;; "An object of class 'Foo' isa 'Bar'" / "A reference of type 'ARRAY' isa …"
;;; / "The class (or class-like) 'Foo' isa …" / "undef isa …".  PCL used to
;;; print "The object isa Bar" for all four, which is both wrong text and, more
;;; importantly, the same KEY for four different assertions (descriptions are
;;; join keys for the skip-registry and tools/sweep-diff.pl).
(defun %test-thing-kind (thing)
  "Test::More's four-way classification of an isa_ok/can_ok invocant.  An
   object is what Scalar::Util::blessed answers for (Test::More asks it), so
   a qr// is an object of class Regexp (#6141)."
  (cond ((test-undef-p thing) :undef)
        ((zerop (length (to-string (p-ref thing)))) :class)
        ((not (eq (%p-builtin-blessed thing) *p-undef*)) :object)
        (t :reference)))

(defun %test-thing-name (thing)
  "How Test::More names THING in an isa_ok description."
  (let ((kind (%test-thing-kind thing)))
    (case kind
      (:undef     "undef")
      (:object    (format nil "An object of class '~A'" (to-string (p-ref thing))))
      (:reference (format nil "A reference of type '~A'" (to-string (p-ref thing))))
      (:class     (format nil "The class (or class-like) '~A'" (to-string thing)))
      (t (error "%test-thing-name: unhandled thing kind ~S" kind)))))

(defun %test-isa-diag (thing class)
  "Test::More's failure diagnostic for isa_ok."
  (let ((kind (%test-thing-kind thing)))
    (case kind
      (:undef     "    undef isn't defined")
      (:object    (format nil "    The object of class '~A' isn't a '~A'"
                          (to-string (p-ref thing)) class))
      (:reference (format nil "    The reference of type '~A' isn't a '~A'"
                          (to-string (p-ref thing)) class))
      (:class     (format nil "    The class (or class-like) '~A' isn't a '~A'"
                          (to-string thing) class))
      (t (error "%test-isa-diag: unhandled thing kind ~S" kind)))))

;;; THE VERDICT is Test::More's: `$thing->isa($class)` -- the METHOD, so an
;;; overriding isa answers -- with an error that says the thing has no isa
;;; method (`Can't (locate|call) method "isa"`) read as false and any other
;;; error a die; and for an UNBLESSED reference UNIVERSAL::isa($thing,
;;; $class), the function whose reftype rule makes `isa_ok([], 'ARRAY')` pass
;;; (#206).  An undefined value has no method at all: false without the call.
(defun %test-isa-verdict (thing class kind)
  (case kind
    (:undef nil)
    (:reference (p-true-p (UNIVERSAL::pl-isa thing class)))
    ((:object :class)
     (handler-case (p-true-p (p-method-call thing "isa" class))
       (error (e)
         (let ((err (to-string (%p-caught-perl-value e))))
           (if (ppcre:scan "^Can't (locate|call) method \"isa\"" err)
               nil
               (p-die (format nil "WHOA! I tried to call ->isa on your ~A and got some weird error.~%Here's the error.~%~A~%"
                              (string-downcase (symbol-name kind)) err)))))))
    (t (error "%test-isa-verdict: unhandled thing kind ~S" kind))))

;;; THE DESCRIPTION (#6141): a given NAME -- any defined value, '' included --
;;; is quoted into Test::More's `'NAME' isa 'CLASS'`, and the failure says
;;; `'NAME' isn't a 'CLASS'` (`'NAME' isn't defined` for an undefined thing);
;;; without one, the four kinds' own wording above.
(defun pl-isa_ok (object class &optional name)
  (let* ((cls  (to-string (unbox class)))
         (kind (%test-thing-kind object))
         (given (test-display-value name))
         (nm   (if given
                   (format nil "'~A' isa '~A'" given cls)
                   (format nil "~A isa '~A'" (%test-thing-name object) cls))))
    (if (%test-isa-verdict object cls kind)
        (test-ok t nm)
        (test-ok nil nm (cond ((null given) (%test-isa-diag object cls))
                              ((eq kind :undef) (format nil "    '~A' isn't defined" given))
                              (t (format nil "    '~A' isn't a '~A'" given cls)))))))

;;; new_ok(CLASS, \@ARGS, NAME) (#6142, s548c) -- Test::More's: no prototype
;;; (the argument list flattens, as is_deeply's); `$args ||= []' and
;;; `$obj = $class->new(@$args)' under _try (an eval that leaves $@ alone).
;;; When new returns, the row is isa_ok's on what it returned, CLASS and NAME
;;; (so `new_ok('Foo')' is "An object of class 'Foo' isa 'Foo'", an undef or
;;; another class's object fails with isa_ok's diagnostic); when new DIES, a
;;; failing row `CLASS->new() died' (`undef' for an undefined CLASS) and
;;; `    Error was:  ERROR'.  Returns the object (undef after a die).  No
;;; argument at all is Test::Builder's croak.
(defun pl-new_ok (&rest args)
  (let ((flat (coerce (p-flatten-args args) 'list)))
    (when (null flat)
      (p-die "new_ok() must be given at least a class"))
    (destructuring-bind (class &optional argsref name &rest more) flat
      (declare (ignore more))
      (let ((obj *p-undef*) (err nil))
        (handler-case
            (setf obj (apply #'p-method-call class "new"
                             (if (and argsref (p-true-p argsref))
                                 (coerce (p-cast-@ argsref :strict) 'list)
                                 '())))
          (error (e) (setf err (to-string (%p-caught-perl-value e)))))
        (if err
            (apply #'test-ok nil
                   (format nil "~A->new() died"
                           (if (test-undef-p class) "undef" (to-string class)))
                   (ppcre:split "\\n" (format nil "    Error was:  ~A"
                                              (string-right-trim '(#\Newline) err))))
            (pl-isa_ok obj class name))
        obj))))

;;; can_ok(object, methods...)
;;; Test::More: the class is `ref $proto || $proto`, the description names the
;;; single method when there is exactly one, and the two degenerate calls —
;;; empty invocant, no methods — are FAILURES with their own diagnostics
;;; (`can_ok('Foo')` used to emit "->can(...)" with an empty "method(s) not
;;; found:" list, which named neither the class nor the mistake).
(defun %test-can-ok-class (object)
  (let ((r (to-string (p-ref object))))
    (if (plusp (length r)) r (to-string (unbox object)))))

(defun pl-can_ok (object &rest methods)
  ;; `can_ok($class, @methods, @accessors)`: the METHOD list flattens (#3245;
  ;; it read `main->can('ARRAY(0x1)')`).  The object is can_ok's `$` slot.
  (let ((names (mapcar #'to-string (%test-flat-values methods)))
        (cls   (%test-can-ok-class object)))
    (cond
      ((zerop (length cls))
       (test-ok nil "->can(...)" "    can_ok() called with empty class or reference"))
      ((null names)
       (test-ok nil (format nil "~A->can(...)" cls)
                "    can_ok() called with no methods"))
      (t
       (let ((missing (remove-if (lambda (m) (p-true-p (p-can object m))) names))
             (desc (if (= 1 (length names))
                       (format nil "~A->can('~A')" cls (first names))
                       (format nil "~A->can(...)" cls))))
         (if (null missing)
             (test-ok t desc)
             (apply #'test-ok nil desc
                    (mapcar (lambda (m) (format nil "    ~A->can('~A') failed" cls m))
                            missing))))))))

;;; explain(...) — Test::More returns a Data::Dumper rendering for note/diag.
;;;
;;; Test::More::explain passes a NON-ref through unchanged and renders every
;;; REF with Data::Dumper under Indent(1), Terse(1), Sortkeys(1).  PCL used to
;;; stringify instead, so every is_deeply failure that printed its operands
;;; read `got 'ARRAY(0x53)'` — the value was there and the diagnosis was not
;;; (task #236: ~40 CPAN-board rows had no usable cause line).
;;;
;;; The shape test is the one test-deeply-equal already uses — unbox one level,
;;; then vector = array ref, hash-table = hash ref, box = scalar ref — so
;;; anything is_deeply can WALK, explain can PRINT.
;;;
;;; Layout, key order, quoting and the bless/backslash/sub forms are the live
;;; `perl` answers (probed s374).  Two deliberate differences from Dumper:
;;;   * no trailing newline — pl-diag splits on newline and would print a bare
;;;     `# ` line after every dump;
;;;   * an integer prints bare and everything else quoted ('1.5', and '10' for
;;;     the string "10").  Dumper's XS reads the SV's flags; PCL's CL
;;;     integer-vs-float-vs-string types carry the same distinction.
;;; A shape with no Dumper form here (a glob ref) falls back to its
;;; stringification — the old behaviour for everything, and still no worse.

(defvar *dumper-seen* nil
  "Alist of ref identity -> the $VAR1 path it was first printed at, so a cycle
   or a shared ref prints the back-reference Dumper prints instead of looping.")

(defun %dumper-quote (s)
  "Dumper's _quote: single-quoted, with ' and \\ escaped."
  (with-output-to-string (out)
    (write-char #\' out)
    (loop for c across s
          do (when (or (char= c #\') (char= c #\\)) (write-char #\\ out))
          (write-char c out))
    (write-char #\' out)))

(defun %dumper-pad (level)
  (make-string (* 2 level) :initial-element #\Space))

(defun %dumper-atom (v)
  "A non-ref leaf: undef, a bare integer, or a quoted string."
  (cond ((or (null v) (eq v *p-undef*)) "undef")
        ((integerp v) (princ-to-string v))
        (t (%dumper-quote (to-string v)))))

(defun %dumper-ref-p (inner)
  "Is INNER (one unbox down) a shape this renderer dumps structurally?"
  (or (and (vectorp inner) (not (stringp inner)))
      (hash-table-p inner)
      (functionp inner)
      (p-box-p inner)))

(defun %dumper-class (v)
  "The bless class of V, or NIL when V is a plain (unblessed) ref."
  (let ((r (p-ref v)))
    (and (stringp r) (plusp (length r))
         (let ((k (p-reftype v)))
           (and (stringp k) (not (string= r k)) r)))))

(defun %dumper-array (vec level path)
  (if (zerop (length vec))
      "[]"
      (format nil "[~%~{~A~^,~%~}~%~A]"
              (loop for i from 0 below (length vec)
                    collect (concatenate 'string (%dumper-pad (1+ level))
                                         (%dumper-value (aref vec i) (1+ level)
                                                        (format nil "~A->[~D]" path i))))
              (%dumper-pad level))))

(defun %dumper-hash (h level path)
  ;; :__class__ is where a blessed hash stores its class — Dumper prints that
  ;; as the bless() wrapper, never as a key.
  (let ((pairs (sort (loop for k being the hash-keys of h
                           unless (eq k :__class__)
                           collect (cons (to-string k) k))
                     #'string< :key #'car)))
    (if (null pairs)
        "{}"
        (format nil "{~%~{~A~^,~%~}~%~A}"
                (loop for pair in pairs
                      collect (format nil "~A~A => ~A"
                                      (%dumper-pad (1+ level))
                                      (%dumper-quote (car pair))
                                      (%dumper-value (gethash (cdr pair) h) (1+ level)
                                                     (format nil "~A->{~A}" path
                                                             (%dumper-quote (car pair))))))
                (%dumper-pad level)))))

(defun %dumper-body (inner level path)
  "The unblessed rendering of a ref shape."
  (cond ((functionp inner) "sub { \"DUMMY\" }")
        ((and (vectorp inner) (not (stringp inner))) (%dumper-array inner level path))
        ((hash-table-p inner) (%dumper-hash inner level path))
        ((p-box-p inner)
         (concatenate 'string "\\"
                      (%dumper-value inner level (format nil "${~A}" path))))
        (t (%dumper-atom inner))))

(defun %dumper-value (v level path)
  (let* ((inner (if (p-box-p v) (p-box-value v) v))
         (seen  (and (%dumper-ref-p inner) (assoc inner *dumper-seen* :test #'eq))))
    (cond
      (seen (cdr seen))
      ((not (%dumper-ref-p inner)) (%dumper-atom inner))
      (t (push (cons inner path) *dumper-seen*)
         (let ((body  (%dumper-body inner level path))
               (class (%dumper-class v)))
           (if class
               (format nil "bless( ~A, ~A )" body (%dumper-quote class))
               body))))))

;;; explain(undef) answers undef, as perl's `map { ref $_ ? dump : $_ }' does,
;;; so `note explain $x' prints the word (#7445).
(defun pl-explain (&rest args)
  (when (and args (null (rest args)) (not (%pcl-definedp (first args))))
    (return-from pl-explain (p-undef)))
  (format nil "~{~A~^~%~}"
          (mapcar (lambda (a)
                    (let ((inner (if (p-box-p a) (p-box-value a) a)))
                      (if (%dumper-ref-p inner)
                          (let ((*dumper-seen* nil)) (%dumper-value a 0 "$VAR1"))
                          (to-string a))))
                  args)))

;;; pass(name)
(defun pl-pass (&optional name)
  (test-ok t name))

;;; fail(name)
(defun pl-fail (&optional name)
  (test-ok nil name))

;;; skip(reason, count)
;;; Prints skip lines then throws to exit the SKIP: { } labeled block.
;;; This mirrors Perl's Test::More which calls (last SKIP) from inside skip().
(defun pl-skip (reason &optional (count 1))
  (let ((n (truncate (to-number count)))
        (r (to-string (unbox reason))))
    (dotimes (i n)
      (incf *test-count*)
      (%test-record-row t t nil "skip" r)
      (%tap-out "ok ~A # skip~@[ ~A~]~%" *test-count* (%tap-skip-reason reason))))
  (p-last-dynamic "SKIP"))

;;; todo_skip(why, count) (#4884): COUNT rows `not ok N # TODO & SKIP WHY` --
;;; ->details reports each as ok 1, actual_ok 0, type todo_skip -- then `last
;;; TODO`, as Test::More's does.  No COUNT (undef) is one row.
(defun %test-todo-skip-row (why)
  (incf *test-count*)
  (%test-record-row t nil nil "todo_skip" why)
  (%tap-out "not ok ~A # TODO & SKIP~@[ ~A~]~%" *test-count* (%tap-skip-reason why)))

(defun pl-todo_skip (reason &optional count)
  (let ((n (if (and count (%pcl-definedp count)) (truncate (to-number count)) 1))
        (r (to-string (unbox reason))))
    (unless (or (and count (%pcl-definedp count)) *test-no-plan*)
      (p-warn "todo_skip() needs to know $how_many tests are in the block"))
    (dotimes (i n)
      (%test-todo-skip-row r)))
  (p-last-dynamic "TODO"))

;;; subtest NAME => CODE, ARGS (#1576).  Test::Builder's nested stream: the
;;; child has its OWN plan and numbering, written through the SAME %tap-out
;;; four spaces deeper (*tap-indent*), and is reported to the parent as ONE
;;; row.  The child's state is the parent's counters REBOUND, not a second
;;; plan machine (rule 11).  Probed against perl 5.40's Test::More:
;;;   - `# Subtest: NAME' first, at the parent's indentation;
;;;   - no plan by the end: `1..N' printed at the END (done_testing too);
;;;   - no assertions: `1..0', `# No tests run!', and the parent row FAILS as
;;;     `No tests run for subtest "NAME"';
;;;   - skip_all inside: `1..0 # SKIP R', parent `ok N # skip R';
;;;   - a die inside: the child is closed (its plan, the parent row as the
;;;     rows so far say) and the die PROPAGATES -- perl 5.40 does not trap it;
;;;   - the answer is 1 when the child passed, else 0.
(defun %subtest-close (name skip)
  "Close a child stream in the CHILD's state: its plan line and diagnostics.
   Answers (values PASS PARENT-ROW-NAME SKIP-REASON)."
  (cond
    (skip
     (%tap-out "1..0 # SKIP ~A~%" skip)
     (values t nil skip))
    ((zerop *test-count*)
     (%tap-out "1..0~%")
     (%tap-diag "# No tests run!~%")
     (values nil (format nil "No tests run for subtest \"~A\"" name) nil))
    (t
     (when (or *test-no-plan* (null *test-planned*))
       (%tap-out "1..~A~%" *test-count*))
     (let ((planned (and *test-planned* (not *test-no-plan*)
                         (truncate (to-number *test-planned*)))))
       (when (and planned (/= planned *test-count*))
         (%tap-diag "# Looks like you planned ~A test~:P but ran ~A.~%"
                    planned *test-count*))
       (when (plusp *test-failures*)
         (%tap-diag "# Looks like you failed ~A test~:P of ~A~:[~; run~].~%"
                    *test-failures* *test-count*
                    (and planned (/= planned *test-count*))))
       (values (and (zerop *test-failures*)
                    (or (null planned) (= planned *test-count*)))
               nil nil)))))

(defun %subtest-report (name pass row-name skip)
  "The child's ONE row in the PARENT's stream."
  (cond
    (skip
     (incf *test-count*)
     (%test-record-row t t name "skip" skip)
     (%tap-out "ok ~A # skip ~A~%" *test-count* skip))
    (t (test-ok pass (or row-name name)))))

;;; A fork inside the CODE (#6144): Test::Builder keeps `$start_pid' and a
;;; process other than it writes NO ending -- a child that `exit's or dies
;;; inside leaves without the child's plan or the parent row; one whose CODE
;;; returns warns "Forked inside subtest, but subtest never finished!" and
;;; exits 255 (Test::Builder::subtest, perl 5.40.3).
(defun %subtest-forked-return (start-pid)
  (unless (= start-pid (sb-posix:getpid))
    (p-warn (format nil "Forked inside subtest, but subtest never finished!~%"))
    (p-exit 255)))

(defun pl-subtest (name code &rest args)
  (let ((name (to-string (unbox name)))
        (pass nil) (row-name nil) (skip nil)
        (start-pid (sb-posix:getpid)))
    ;; Test::Builder's `$ctx->note("Subtest: $name")': a NOTE, so a newline
    ;; in NAME continues as a `# ' line (#6143).
    (%tap-comment (list (format nil "Subtest: ~A" name)))
    (unwind-protect
         (let ((*tap-indent* (concatenate 'string *tap-indent* "    "))
               (*test-subtest-depth* (1+ *test-subtest-depth*))
               (*test-count* 0) (*test-planned* nil) (*test-no-plan* nil)
               (*test-failures* 0) (*test-skipped* 0) (*test-todo* 0)
               (*test-results* (make-array 0 :adjustable t :fill-pointer 0)))
           (unwind-protect
                (progn
                  (setf skip (catch '%subtest-skip-all
                               (apply #'p-funcall-ref code args)
                               nil))
                  (%subtest-forked-return start-pid))
             (when (= start-pid (sb-posix:getpid))
               (multiple-value-setq (pass row-name skip)
                 (%subtest-close name skip)))))
      (when (= start-pid (sb-posix:getpid))
        (%subtest-report name pass row-name skip)))
    (if pass 1 0)))

;;; Helper: split string (must be before pl-diag/pl-note which use it)
(defun split-string (str delims)
  (let ((result nil)
        (start 0))
    (dotimes (i (length str))
      (when (member (char str i) delims)
        (push (subseq str start i) result)
        (setf start (1+ i))))
    (push (subseq str start) result)
    (nreverse result)))

;;; diag(msg) / note(msg): Test::More joins the flattened message list with ''
;;; and comments each LINE of the result (#3245's sibling: `diag(@lines)`
;;; printed ARRAY(0x..)).  ONE trailing newline ends the last line rather than
;;; starting an empty one (#4883, probed 5.40.3: `diag "x\n"` is `# x`, `note
;;; "\n\n"` two `# ` lines, `diag ""` one).  KIND is the line's kind (#6140): :DIAG
;;; for `diag', :OUT for `note' and a subtest's heading.
(defun %tap-comment-text (msg kind)
  "Write MSG as comment lines of KIND."
  (when (and (plusp (length msg))
             (char= (char msg (1- (length msg))) #\Newline))
    (setf msg (subseq msg 0 (1- (length msg)))))
  (dolist (line (split-string msg '(#\Newline)))
    (%tap-write kind "# ~A~%" (list line))))

;;; An undefined argument is the WORD `undef' (#7445, Test::Builder's
;;; _print_comment); an empty LIST prints nothing; the answer is 0.
(defun %tap-comment (args &optional (kind :out))
  (let ((vals (%test-flat-values args)))
    (when vals
      (%tap-comment-text (format nil "~{~A~}"
                                 (mapcar (lambda (v)
                                           (if (%pcl-definedp v) (to-string v) "undef"))
                                         vals))
                         kind)
      0)))

(defun pl-diag (&rest args)
  (%tap-comment args :diag))

(defun pl-note (&rest args)
  (%tap-comment args))

;;; END hook: check test count.  Skipped entirely in a fork child (pid
;;; differs from plan time) — the parent owns the plan.  It is an END BLOCK,
;;; registered when the TAP layer loads (at `use Test::More`), so the END
;;; blocks defined after it run FIRST, as perl runs Test::Builder's _ending
;;; after a later module's END (Test::NoWarnings' own assertion, #3346).
;;;
;;; THE ENDING (#3651, docs/tap-assertion-audit.md "The exit status").  A run
;;; that use'd a Test::Builder module ends as Test::Builder::_ending does: its
;;; closing diagnostics AND its exit status.  A run driven by perl's t/test.pl
;;; keeps that harness's ending, which sets no status: the planned-but-ran
;;; line (always `tests', as t/test.pl writes it) and, for no_plan, the plan.
;;; Either way a run that ENTERS this hook with a non-zero status (a die, an
;;; unhandled host error, `exit N', an earlier END's $?) is announced -- in
;;; Test::Builder's words, or in t/test.pl mode by a PCL fact line the runners
;;; read (tools/lib/PCLTap.pm's exit_is_verdict), so they can tell a crash
;;; from a status the TAP verdict chose.
(defun %test-entry-status ()
  "The status the program is leaving with as the TAP layer's END runs: $?,
   or when that is 0 the code an unhandled HOST error is exiting with (SBCL's
   own exit-in-progress code, which no $? write records)."
  (let ((s (logand (%p-status) 255)))
    (if (plusp s)
        s
        (let* ((sym (find-symbol "*EXIT-IN-PROGRESS*" "SB-IMPL"))
               (e (and sym (boundp sym) (symbol-value sym))))
          (if (and (integerp e) (plusp e)) (logand e 255) 0)))))

(defun %test-builder-exited (real count)
  "Test::Builder's announcement of a status REAL the run was already leaving
   with; answers REAL, which the ending keeps."
  (if (zerop count)
      (%tap-diag "# Looks like your test exited with ~A before it could output anything.~%"
                 real)
      (%tap-diag "# Looks like your test exited with ~A just after ~A.~%" real count))
  real)

(defun %test-builder-plan-verdict (plan count failed)
  "The closing lines and status for a run that met no real exit: PLAN is
   the plan's count (a no_plan run's plan is printed now, from COUNT)."
  (let ((extra (- count plan)))
    (unless (zerop extra)
      (%tap-diag "# Looks like you planned ~A test~:P but ran ~A.~%" plan count))
    (when (plusp failed)
      (%tap-diag "# Looks like you failed ~A test~:P of ~A~:[~; run~].~%"
                 failed count (/= extra 0)))
    (cond ((plusp failed) (min failed 254))
          ((/= extra 0) 255)
          (t 0))))

(defun %test-builder-ending (real)
  "Test::Builder::_ending: print its closing diagnostics and answer the exit
   status (NIL = leave the status alone).  REAL = %test-entry-status."
  (let ((count *test-count*)
        (failed *test-failures*)
        (plan (cond (*test-no-plan* :no-plan)
                    (*test-planned* (truncate (to-number *test-planned*))))))
    (cond
      ((or *test-ended-early* (not (or plan (plusp count) (plusp failed)))) nil)
      ((and (null plan) (plusp count))
       (%tap-diag "# Tests were run but no plan was declared and done_testing() was not seen.~%")
       (cond ((plusp real) (%test-builder-exited real count))
             ((plusp failed) (min failed 254))
             (t 254)))
      ((plusp real) (%test-builder-exited real count))
      ((zerop count) (%tap-diag "# No tests run!~%") 255)
      (t
       (when (eq plan :no-plan)
         (%tap-out "1..~A~%" count)
         (setf plan count))
       (%test-builder-plan-verdict plan count failed)))))

(defun %test-harness-ending (real)
  "perl's t/test.pl END: the planned-but-ran line and a no_plan run's plan;
   no status of its own.  REAL, when non-zero, gets PCL's fact line -- only
   in a run that USED the layer (a plan or a row), as Test::Builder's own
   ending says nothing then: the harness preloads this layer into every
   fresh_perl / runperl CHILD too, and a child that exits 1 from a BEGIN
   prints exactly what perl's does (perl-tests/blocks.t's `BEGIN{exit 1}')."
  (when (and *test-planned* (/= *test-count* *test-planned*))
    (%tap-diag "# Looks like you planned ~A tests but ran ~A.~%"
               *test-planned* *test-count*))
  (when (and (plusp real) (or *test-planned* *test-no-plan* (plusp *test-count*)))
    (%tap-diag "# PCL-EXIT status=~A after=~A~%" real *test-count*))
  (when *test-no-plan*
    (%tap-out "1..~A~%" *test-count*))
  nil)

(push (lambda ()
        (unless (let ((owner (or *test-original-pid* *test-plan-pid*)))
                  (and owner (/= owner (sb-posix:getpid))))
          (let* ((real (%test-entry-status))
                 (new (if *p-test-builder-used*
                          (%test-builder-ending real)
                          (%test-harness-ending real))))
            (when (and new (/= new real))
              (%p-set-status new)))
          ;; Crash localization: running FEWER tests than planned means the run is
          ;; INCOMPLETE.  Emit a neutral, machine-parseable fact (the exit hook
          ;; fires both on a clean EOF and on an unhandled condition under
          ;; --non-interactive, and cannot itself tell which).  The *sweep* knows
          ;; the SBCL exit code and refines this into either "crashed mid-file
          ;; (crash site ~test N+1)" or "reached EOF but under-counted".  Like
          ;; PCL-EXIT it is a line for the RUNNERS, written as a diagnostic
          ;; (#6140): on their single stream under PCL_TAP_DIAG=stdout, on
          ;; STDERR otherwise -- never a line on a program's STDOUT perl lacks.
          (when (and *test-planned* (< *test-count* *test-planned*))
            (%tap-diag "# PCL-INCOMPLETE last=~A planned=~A desc=~A~%"
                       *test-count* *test-planned* (or *last-test-name* "?"))
            (force-output))))
      *end-blocks*)

;;; Stubs for common test-infrastructure functions that may not be loaded yet.
;;; These are typically provided by loc_tools.pl or similar helpers.
;;; Exported from :pcl so user packages that (:use :pcl) get the default.
(%tap-export '(pl-locales_enabled))
(defun pl-locales_enabled (&rest args) (declare (ignore args)) 0)

;;; _diag: helper used in some Perl core tests (e.g. index.t) to print
;;; diagnostic info on failure. Defined in Perl's lib/Test/More.pm as
;;; a simple alias for diag(). We stub it here to prevent crashes when
;;; a test fails and calls _diag.
(%tap-export '(pl-_diag))
(defun pl-_diag (&rest args)
  (apply #'pl-diag args))

;;; charset_tools.pl stubs — identity functions on non-EBCDIC platforms.
;;; Perl test files require './charset_tools.pl' to get these, but since
;;; BEGIN-block require doesn't reliably define functions at the right time,
;;; we provide them here (test-only; not in the production runtime).
;;; `unicode_to_native` and `native_to_unicode` are NOT here: they are real
;;; utf8:: builtins, defined once in cl/pcl-runtime.lisp.  Defining them again
;;; here redefined the same :pcl symbol — the TAP layer loads after the runtime,
;;; so this copy silently won and the function behaved differently depending on
;;; whether Test::More was loaded, with a "redefining …" warning on stderr for
;;; 17 sweep files.  Only the four names with no runtime twin belong here.
(%tap-export '(pl-uni_to_native pl-native_to_uni
          pl-byte_utf8a_to_utf8n pl-utf8_to_byte))
(defun pl-uni_to_native (n) (pcl:unbox n))
(defun pl-native_to_uni (n) (pcl:unbox n))
(defun pl-byte_utf8a_to_utf8n (n) (pcl:unbox n))
(defun pl-utf8_to_byte (n) (pcl:unbox n))

;;; skip_without_dynamic_extension(module, count)
;;; Perl's t/test.pl asks %Config whether the extension was BUILT and skips
;;; only then.  PCL used to skip unconditionally — a claim about the
;;; environment it never checked, and a false one for any module PCL can in
;;; fact load (`IO` resolves to lib/IO.pm, so readline.t's four rows were
;;; skipped on a false premise while Devel::Peek's two really are missing).
;;; Ask the loader, which is our %Config.
(%tap-export '(pl-skip_without_dynamic_extension))
(defun pl-skip_without_dynamic_extension (module &optional (count 1))
  (let* ((mod (pcl:to-string (pcl:unbox module)))
         ;; The probe is deliberate, so its FAILURE is not news: a missing
         ;; module's load banner on *error-output* would land in the middle of
         ;; the TAP stream (the sweep folds stderr into stdout), splitting a
         ;; row in half and costing the file its clean status.  Measured on
         ;; undef.t, which went PASS 35/35 -> PARTIAL 30/35 on the noise alone.
         (available (handler-case
                        (let ((*error-output* (make-broadcast-stream)))
                          (%test-load-module mod :do-import nil)
                          t)
                      (error () nil))))
    (unless available
      (pl-skip (format nil "~A was not built" mod) count))))

;;; next_test()
;;; Perl test.pl: allocate and return the next test number.
;;; Useful when a test block prints "ok N" directly rather than calling ok/is.
(%tap-export '(pl-next_test))
(defun pl-next_test (&rest args)
  (declare (ignore args))
  (pcl:make-p-box (incf *test-count*)))

;;; which_perl() — Perl test.pl helper: the interpreter a sub-process runs.
;;; Users: perl-tests/closure.t and pack.t, and 19 files of perl's own t/.
;;;
;;; It used to return a LITERAL perlbrew path (task #207/#278) — machine-specific,
;;; so the repo only worked on its author's box.  It now returns $^X, which the
;;; runtime derives at load time ($PERL, else `command -v perl`, else "perl"),
;;; and DIES rather than guess if that resolves to nothing.
;;;
;;; It resolves $PCLPERL FIRST (task #348, landed s406), exactly as the stub
;;; perl-tests/t/test.pl's _pcl_child_perl does for fresh_perl_*/runperl: under
;;; the PCL harness that names tools/pclperl-for-tests, so a child these tests
;;; spawn runs PCL and its assertions say something about PCL.  Returning $^X
;;; unconditionally (the s400 state) made every such child run REAL perl, so
;;; the rows compared perl to perl and were vacuous — the #90 policy hole.
;;; PCL_FRESH_PERL=real forces the real perl (comparison mode), and outside the
;;; harness $PCLPERL is unset, so an oracle run is unaffected.
;;;
;;; The switch was implemented and measured in s400 and then HELD, because two
;;; files then lost coverage instead of gaining honesty (#176/#204: a file that
;;; hangs or aborts contributes NO rows): run/cloexec.t hung at its first
;;; backtick child (task #346, the cause turned out to be #358 — `open` on a
;;; closed fd spun on EBADF) and closure.t lost rows to PCL's nested-sub capture
;;; gap (task #347).  Both are fixed, which is what unblocked this.
(%tap-export '(pl-which_perl))
(defun pl-which_perl (&rest args)
  (declare (ignore args))
  (let* ((x (and (boundp '|$^X|)
                 (pcl:to-string (pcl:unbox (symbol-value '|$^X|)))))
         (forced-real (equal (sb-ext:posix-getenv "PCL_FRESH_PERL") "real"))
         (pclperl (and (not forced-real) (sb-ext:posix-getenv "PCLPERL")))
         (chosen (if (and pclperl (plusp (length pclperl))) pclperl x)))
    (unless (and chosen (plusp (length chosen)))
      (error "which_perl(): no interpreter resolved — $^X names none"))
    (pcl:make-p-box chosen)))

;;; run_perl(switches => [...], prog => "code") — Perl test.pl helper.
;;;
;;; Deliberately NOT implemented here: the transpilable stub perl-tests/t/test.pl
;;; defines run_perl in Perl on top of _pcl_child_perl, and BOTH populations
;;; reach that stub (perl-tests/test.pl is a redirect to it, the companion
;;; suite's shadow t/ overlays it), so a second copy in Lisp would be the same
;;; behaviour maintained twice.  This arm is reached only by a file that calls
;;; run_perl WITHOUT requiring test.pl — measured s400: zero such files in
;;; perl-tests/ and in perl's t/.
;;;
;;; It used to return undef, which the caller then judged: a value that cannot
;;; be right, produced silently, i.e. exactly the rule-12 (and #202) failure
;;; mode.  If the arm is ever reached, it says so.
(%tap-export '(pl-run_perl))
(defun pl-run_perl (&rest args)
  (declare (ignore args))
  (error "run_perl(): PCL's CL harness has no child launcher — the test must ~
          require './test.pl' (perl-tests/t/test.pl), which defines run_perl"))

;;; unlink_all(@files) — Perl test.pl helper: delete the named files, returning
;;; the count that are gone afterwards (t/test.pl counts an already-absent file
;;; too).  A standard cleanup helper across t/op and t/io; defined here in the
;;; harness lib (not pcl-runtime.lisp) because it is test infrastructure.
(%tap-export '(pl-unlink_all))
(defun pl-unlink_all (&rest files)
  (let ((count 0))
    (dolist (f files)
      (let ((path (pcl:to-string (pcl:unbox f))))
        (when (> (length path) 0)
          (ignore-errors (delete-file path))
          (unless (probe-file path)
            (incf count)))))
    (pcl:make-p-box count)))

;;; _qq(val) — Perl test.pl helper: wrap a value in double-quotes for display.
;;; e.g., _qq("hello") → '"hello"'
(%tap-export '(pl-_qq))
(defun pl-_qq (&rest args)
  (let* ((raw (if args (car args) pcl::*p-undef*))
         (s   (if (eq raw pcl::*p-undef*) nil (pcl:to-string raw))))
    (pcl:make-p-box
     (if (null s) "undef" (format nil "\"~A\"" s)))))

;;; eq_hash(\%h1, \%h2) — Perl test.pl helper: deep-equal comparison of two hash refs.
;;; Returns 1 (true) if both hashes have the same keys/values, "" (false) otherwise.
(defun pl-eq_hash (ref1 ref2 &rest rest)
  (declare (ignore rest))
  ;; UNWRAP ONCE.  This used to be (p-box-value (unbox ref)) — two unwraps for
  ;; one box — so every real call type-errored on the hash-table `unbox`
  ;; already returned, killing the whole test file.  The function had never
  ;; worked; an inverse probe (task #202) was the first thing to run it.
  ;; Same shape as pl-eq_array's unwrap, deliberately.
  (let ((h1 (if (pcl:p-box-p ref1) (pcl:p-box-value ref1) ref1))
        (h2 (if (pcl:p-box-p ref2) (pcl:p-box-value ref2) ref2)))
    (unless (and (hash-table-p h1) (hash-table-p h2))
      (return-from pl-eq_hash (pcl:make-p-box "")))
    (unless (= (hash-table-count h1) (hash-table-count h2))
      (return-from pl-eq_hash (pcl:make-p-box "")))
    (maphash (lambda (k v)
               (unless (nth-value 1 (gethash k h2))
                 (return-from pl-eq_hash (pcl:make-p-box "")))
               (let ((v2 (gethash k h2)))
                 (unless (equal (pcl:to-string v) (pcl:to-string v2))
                   (return-from pl-eq_hash (pcl:make-p-box "")))))
             h1)
    (pcl:make-p-box 1)))

;;; ----------------------------------------------------------------------------
;;; Sweep-harness loader with per-form recovery.
;;;
;;; This is TEST INFRASTRUCTURE, not Perl runtime semantics — it lives here in the
;;; harness library (loaded only by the sweep / gate), never in pcl-runtime.lisp
;;; (which ships with every transpiled program).
;;;
;;; It loads a generated test file one top-level form at a time and continues past
;;; an uncaught error in any single form, instead of aborting the whole file the
;;; way plain LOAD does.  So one not-supported statement — e.g. `pack "P"` in a bare
;;; loop, or `die if $@` after a string eval PCL can't satisfy — no longer swallows
;;; every test after it; the remaining statements still run and emit their TAP.
;;;
;;; Faithful to LOAD for PCL's output: (a) the reader tracks *package* between forms
;;; exactly as LOAD does, so `(in-package ...)` forms affect later reads; (b) every
;;; eval-when wrapper PCL emits includes :execute, so a per-form EVAL fires the same
;;; situations a LOAD would.  A file with no uncaught top-level die evaluates
;;; identically, form for form.  Each caught error is still printed on *error-output*
;;; (recovered, not hidden) so the planned-vs-emitted check flags the under-count.
;;;
;;; ---- The line-atomic stderr wrapper (task #723) ----------------------------
;;;
;;; The sweep and the companion runner capture the child as `>$tmp 2>&1`: ONE
;;; file, two descriptors.  Descriptor 2 is UNBUFFERED (perl's rule, and #542's
;;; %p-std-buffering implements it), so a multi-write diagnostic reaches the
;;; file in PIECES, while descriptor 1 is block-buffered and empties in 8 KB
;;; slabs.  When a slab lands between two pieces of one stderr line, the next
;;; stdout line loses its column-0 anchor and the TAP parser cannot count it —
;;; exactly ONE row per affected file, and WHICH row moves with any change in
;;; output volume (that is why #542 turned two long-standing glue points into
;;; two "lost" pass rows: reset.t ok 35, tr.t ok 223).
;;;
;;; MEASURED writer: SBCL's own `While evaluating the form starting at line N,
;;; column C~% of #P"...":~%` context note.  It is printed by a HANDLER-BIND on
;;; ERROR inside sb-impl::load-as-source — reached here when an eval'd form
;;; LOADs a cached module transpile from ~/.pcl-cache — so it fires as the
;;; condition passes by even though a perl-level `eval {}` goes on to handle it
;;; and nothing else is ever printed.  Its trailing `~%` is a separate write
;;; from the text, which is the gap the stdout slab fell into.
;;;
;;; The fix is not about that one writer: *error-output* is bound to a stream
;;; that buffers until a newline and then emits the whole line in ONE
;;; write-string, and any partial line left when the load finishes is flushed
;;; TERMINATED.  Glue is then impossible regardless of who writes in pieces.
;;; Harness-only — this file is loaded by the sweep and the companion runner,
;;; never by a shipped program — so there is no perl-fidelity constraint on
;;; stderr buffering here.
(defclass %line-atomic-stream (sb-gray:fundamental-character-output-stream)
  ((under :initarg :under :reader %las-under
          :documentation "The real stderr stream every completed line goes to.")
   (pending :initform (make-array 256 :element-type 'character
                                  :adjustable t :fill-pointer 0)
            :reader %las-pending
            :documentation "Characters written since the last newline.")))

(defun %las-emit (s)
  "Write the pending characters to the underlying stream as ONE write-string."
  (let ((p (%las-pending s)))
    (when (plusp (fill-pointer p))
      (write-string (coerce p 'simple-string) (%las-under s))
      (finish-output (%las-under s))
      (setf (fill-pointer p) 0))))

(defun %las-append (s string start end)
  (let ((p (%las-pending s)))
    (loop for i from start below end
          do (vector-push-extend (char string i) p))))

(defun %las-flush-terminated (s)
  "End of a top-level form: nothing may stay unterminated across the boundary,
   or the next stdout slab could still land inside it."
  (let ((p (%las-pending s)))
    (when (plusp (fill-pointer p))
      (vector-push-extend #\Newline p)
      (%las-emit s))))

(defmethod sb-gray:stream-write-char ((s %line-atomic-stream) ch)
  (vector-push-extend ch (%las-pending s))
  (when (char= ch #\Newline) (%las-emit s))
  ch)

(defmethod sb-gray:stream-write-string ((s %line-atomic-stream) string
                                        &optional (start 0) end)
  ;; Bulk path: everything up to and including the LAST newline is one emit,
  ;; the tail stays pending.  (Per-character would work but this stream sees
  ;; every warning a suite file prints.)
  (let* ((end (or end (length string)))
         (nl (position #\Newline string :from-end t :start start :end end)))
    (cond (nl (%las-append s string start (1+ nl))
              (%las-emit s)
              (%las-append s string (1+ nl) end))
          (t (%las-append s string start end))))
  string)

(defmethod sb-gray:stream-line-column ((s %line-atomic-stream))
  ;; What `~&` / FRESH-LINE asks.  The pending buffer never holds a newline
  ;; (stream-write-char emits on one), so its length IS the column.
  (fill-pointer (%las-pending s)))

;; FORCE-OUTPUT/FINISH-OUTPUT deliberately do NOT flush a partial line: that
;; is the one thing this stream exists to prevent.  The completed lines are
;; already through (%las-emit finishes each one).
(defmethod sb-gray:stream-force-output ((s %line-atomic-stream))
  (declare (ignore s))
  nil)

(defmethod sb-gray:stream-finish-output ((s %line-atomic-stream))
  (declare (ignore s))
  nil)

(defun p-load-with-recovery (path)
  "Load PATH one top-level form at a time, continuing past a form that dies.
   Wrapped in %p-with-wide-upgrade because the TAP layer writes with `format t`
   rather than through p-print, so the wide-character rule that %p-guarded-write
   applies to a perl `print` does not reach it — and since #1115 STDOUT is a
   BYTE handle, one non-ASCII test description would signal inside the write and
   take the whole file with it."
  (%p-with-wide-upgrade (%p-load-forms-with-recovery path)))

(defun %p-load-forms-with-recovery (path)
  (with-open-file (stream path :direction :input :external-format :utf-8)
    (let* ((*load-pathname* (pathname path))
           (*load-truename* (ignore-errors (truename path)))
           (eof '#:eof)
           (errs 0)
           (atomic (make-instance '%line-atomic-stream :under *error-output*)))
      ;; ONE binding for the whole load, so the recovery diagnostics below are
      ;; line-atomic too.  A form that RE-POINTS stderr (`open STDERR,'>',…`)
      ;; setf's this binding and every later form sees the new stream, exactly
      ;; as before; what is left pending in ATOMIC still reaches the original.
      (let ((*error-output* atomic))
        (unwind-protect
             (loop
              (let ((form (handler-case (read stream nil eof)
                            (error (e)
                              (%p-diag
                               "~&; PCL recovery: unreadable form, stopping: ~A~%" e)
                              eof))))
                (when (eq form eof) (return))
                ;; The depth is bound per form: a BEGIN that dies leaves the
                ;; frames it set (p-begin-enter).
                (handler-case (let ((*pcl-sub-call-depth* *pcl-sub-call-depth*))
                                (eval form))
                  (error (e)
                    (incf errs)
                    (%p-diag
                     "~&; PCL recovery: top-level form aborted (recovered): ~A~%" e)))
                (%las-flush-terminated atomic)))
          (%las-flush-terminated atomic))
        (when (plusp errs)
          (%p-diag "~&; PCL recovery: ~D top-level form(s) aborted in ~A~%" errs path)))
      (values))))

;;; ----- Test::More->builder / Test::Builder ------------------------------
;;;
;;; PCL's TAP layer *is* the builder — there is no Test::Builder object behind
;;; it — but essentially every CPAN suite opens with
;;;   my $builder = Test::More->builder;
;;;   binmode($builder->failure_output, ':utf8') if $] >= 5.008;
;;; so with no `builder` method at all the file dies before its first
;;; assertion.  That was the single cause of 22 of Capture-Tiny's 24 t-files
;;; (task #199).  Only the three output-handle accessors are answered, and
;;; they answer with PCL's own filehandle designators (handle NAME strings,
;;; which p-get-stream/%p-resolve-fh accept everywhere a handle is taken), so
;;; `binmode`, `print {…}` and `fileno` on them all work for real.
;;;
;;; Besides those, has_plan / skip_all / skip / is_passing and the
;;; Test::Builder::Module->builder class method are answered (#3400, the
;;; Test::Requires skip path), and the methods with a one-line faithful
;;; meaning a Test::Builder-based module calls (ok diag note plan done_testing
;;; current_test cmp_ok exported_to maybe_regex -- #3346 #4186 #4203; the
;;; census of Test::Pod / Test::Warn / Test::Deep / Test::Fatal /
;;; Test::NoWarnings / Test::LeakTrace is in task #4186), and since s539a the
;;; state reads and delegations at the end of this file (parent
;;; expected_tests level in_todo todo details summary no_plan BAIL_OUT is_eq
;;; isnt_eq is_num isnt_num like unlike explain subtest -- #3823 #3495; the census against
;;; perl's method list is in docs/tap-assertion-audit.md).  Every OTHER Test::Builder method is deliberately absent: method dispatch
;;; then dies "Can't locate object method \"X\" via package \"Test::Builder\"",
;;; naming the gap, instead of a stub returning a plausible wrong value that
;;; would silently corrupt a file's counts (CLAUDE.md rule 12).
(p-defpackage |Test::Builder|)
(p-defpackage |Test::More|)
(p-defpackage |Test::Simple|)
;; The skip / skip_all METHODS share their names with the TAP layer's own
;; pl-skip / pl-skip_all, which Test::Builder inherits from :pcl -- shadow them
;; so the method defuns below define Test::Builder's symbols, never the
;; runtime's (the %p-reserve-sub-name rule).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (shadow '("PL-SKIP" "PL-SKIP_ALL" "PL-OK" "PL-DIAG" "PL-NOTE" "PL-PLAN"
            "PL-DONE_TESTING" "PL-CMP_OK")
          (find-package "Test::Builder"))
  ;; The #3823 / #3495 methods: every name shadowed, so a defun below can
  ;; never redefine a :pcl function a user package inherits (pl-like, …).
  (shadow (mapcar #'%pcl-cl-sub-name
                  '("parent" "expected_tests" "level" "in_todo" "todo"
                    "summary" "details" "no_plan" "BAIL_OUT" "BAILOUT"
                    "explain" "is_eq" "isnt_eq" "is_num" "isnt_num" "like"
                    "unlike" "subtest" "todo_skip"))
          (find-package "Test::Builder")))

(defvar *test-builder-singleton* nil
  "The one Test::Builder object.  Test::Builder->new is a singleton in real
   Test::Builder too, and test files compare identity.")

(defun %test-builder ()
  (or *test-builder-singleton*
      (setf *test-builder-singleton*
            (p-bless (p-backslash (make-hash-table :test #'equal)) "Test::Builder"))))

(defun |Test::Builder|::pl-new (&rest args)
       (declare (ignore args))
       (%test-builder))

;; `Test::More->import(LIST)` written as a call (`BEGIN { require Test::More;
;; Test::More->import(tests => 2) }`): what p-use does with the list (#6860).
(defun %test-import-method (self args)
  (%test-module-imported (to-string (unbox self))
                         (or (%pcl-find-package *pcl-current-package*) *package*))
  (%test-import (p-flatten-args args))
  (p-undef))
(defun |Test::More|::pl-import (self &rest args)
  (%test-import-method self args))
(defun |Test::Simple|::pl-import (self &rest args)
  (%test-import-method self args))

(defun |Test::More|::pl-builder (&rest args)
       (declare (ignore args))
       (%test-builder))

;; ->output / ->failure_output / ->todo_output (#6140): the three streams
;; %tap-stream-for reads.  A SETTER is Test::Builder::_new_fh: a filehandle
;; (a glob, a glob reference, an IO object, a lexical or tied handle) is kept
;; as it is; a SCALAR reference is opened for appending in memory; anything
;; else is a file NAME opened for writing and autoflushed; an open that fails
;; dies as perl's croak does.  The GETTER answers what was set, else the
;; layer's own stream in a handle -- so `binmode($builder->failure_output,
;; ':utf8')' re-layers the stream the diagnostics really go to (in place,
;; #2777).  Under PCL_TAP_DIAG=stdout (the runners' single stream) a setter is
;; ignored and a getter answers the handle NAME, as before #6140: real
;; Test::Builder's defaults, STDOUT / STDERR / STDOUT.
(defun %tap-new-fh-1 (v)
  "V: the argument's VALUE -- a reference (an is-ref box), a stream, a glob,
   a string."
  (cond
    ((and (p-box-p v) (p-box-is-ref v) (p-box-p (p-box-value v)))
     (let ((h (make-p-box nil)))
       (unless (p-true-p (%p-open-impl h ">>" v t))
         (p-die (format nil "Can't open scalar ref ~A: ~A~%" (to-string v) (to-string (p-errno-string)))))
       h))
    ((and (not (stringp v)) (not (numberp v)) (ignore-errors (p-get-stream v))) v)
    (t
     (let ((h (make-p-box nil)))
       (unless (p-true-p (%p-open-impl h ">" (to-string v) t))
         (p-die (format nil "Can't open test output log ~A: ~A~%" (to-string v) (to-string (p-errno-string)))))
       (setf (gethash (p-get-stream h) *p-autoflush-handles*) t)
       h))))

(defun %tap-new-fh (a)
  (let ((v (if (and (p-box-p a) (not (p-box-is-ref a))) (p-box-value a) a)))
    (%tap-new-fh-1 v)))

(defun %tap-handle-method (index args)
  "Test::Builder's output (INDEX 0), failure_output (1), todo_output (2)."
  (let ((a (first args)))
    (cond
      ((eq (%tap-diag-mode) :stdout)
       (make-p-box (if (= index 1) "STDERR" "STDOUT")))
      (t
       (when (and args (%pcl-definedp a))
         (setf (svref *tap-handles* index) (%tap-new-fh a)))
       (or (svref *tap-handles* index)
           (let ((own (if (= index 1) *tap-err-stream* *tap-stream*)))
             (make-p-box (or own (if (= index 1) "STDERR" "STDOUT")))))))))

(defun |Test::Builder|::pl-output (self &rest args)
       (declare (ignore self))
       (%tap-handle-method 0 args))

(defun |Test::Builder|::pl-failure_output (self &rest args)
       (declare (ignore self))
       (%tap-handle-method 1 args))

(defun |Test::Builder|::pl-todo_output (self &rest args)
       (declare (ignore self))
       (%tap-handle-method 2 args))


;;; Test::More's functions ARE subs in the Test::More stash (#3245): perl's
;;; `Test::More->can('ok')`, `defined &Test::More::ok` and `\&Test::More::is`
;;; answer the sub.  Here they are pcl: functions the Test::More package
;;; INHERITS, and p-can counts only a package's OWN symbols (an inherited pcl:
;;; built-in is not a method), so each exported name gets its own symbol in
;;; |Test::More| -- shadowed, as a p-sub's name is (%p-reserve-sub-name) --
;;; bound to the same function.  The list is perl's @Test::More::EXPORT; a name
;;; the TAP layer does not implement is left absent (can answers false, as for
;;; any undefined sub), never stubbed.
(defparameter *test-more-export-names*
  '("ok" "use_ok" "require_ok" "is" "isnt" "like" "unlike"
    "is_deeply" "cmp_ok" "skip" "todo" "todo_skip" "pass" "fail"
    "eq_array" "eq_hash" "eq_set" "plan" "done_testing" "can_ok"
    "isa_ok" "new_ok" "diag" "note" "explain" "subtest"
    "BAIL_OUT")
  "perl's @Test::More::EXPORT, as far as the TAP layer implements it.")

(defun %test-more-stash-install ()
  (let ((pkg (%pcl-find-package "Test::More")))
    (dolist (name *test-more-export-names*)
      (let* ((cl-name (%pcl-cl-sub-name name))
             (src (find-symbol cl-name :pcl)))
        (when (and src (fboundp src))
          (handler-bind ((warning #'muffle-warning))
            (shadow cl-name pkg))
          (let ((own (intern cl-name pkg)))
            (setf (fdefinition own) (fdefinition src)
                  (gethash own *p-declared-subs*) :defined)))))))

(%test-more-stash-install)

;;; A LATER `use Test::More' re-wins a name an earlier import took (#4363):
;;; perl's Exporter assigns the glob again (`*main::ok = \&Test::More::ok', with
;;; a "Prototype mismatch" warning).  The TAP functions are :pcl's, INHERITED by
;;; every user package, so the import itself installs nothing -- and a name an
;;; earlier user-module import SHADOWED (%p-own-code-symbol, #4081) kept that
;;; module's function.  Each such OWN symbol is pointed at the TAP function;
;;; an inherited name is left alone (it already is the TAP function).
(defun %test-more-rewin-exports (pkg module-name)
  "MODULE-NAME (Test::More or Test::Simple) was imported into PKG."
  (dolist (name (if (string= module-name "Test::Simple")
                    '("ok")
                    *test-more-export-names*))
    (let* ((cl-name (%pcl-cl-sub-name name))
           (src (find-symbol cl-name :pcl)))
      (multiple-value-bind (own status) (find-symbol cl-name pkg)
        (when (and src (fboundp src) own (not (eq own src))
                   (member status '(:internal :external)))
          (setf (fdefinition own) (fdefinition src))
          (%p-insensitive-guard own))       ; an import over a proven sub (#6560)
        (when (and src (eq own src))        ; the shared symbol: PKG has it (#7011)
          (%p-tap-hold pkg src))))))
;; Test::Builder::Module->builder (#3400): Test::Requires and every module
;; written on Test::Builder::Module (`use base 'Test::Builder::Module'`)
;; ask its CLASS for the builder; it is the same singleton.  Here for a program that
;; only loads Test::More; lib/Test/Builder/Module.pm (#6627) is the class itself.
(p-defpackage |Test::Builder::Module|)

(defun |Test::Builder::Module|::pl-builder (&rest args)
       (declare (ignore args))
       (%test-builder))

;; The plan as Test::Builder answers it: undef before any plan, "no_plan",
;; or the planned count -- what Test::Requires branches on before it skips.
(defun |Test::Builder|::pl-has_plan (self &rest args)
       (declare (ignore self args))
       (cond (*test-no-plan* "no_plan")
             (*test-planned* (truncate (to-number *test-planned*)))
             (t (p-undef))))

;; ->skip_all(REASON) is plan(skip_all => REASON): prints 1..0 and exits.
(defun |Test::Builder|::pl-skip_all (self &optional reason &rest args)
       (declare (ignore self args))
       (pl-skip_all (and reason (to-string (unbox reason)))))

;; ->skip(REASON) writes ONE skip row and returns; unlike Test::More's skip()
;; it does not leave a SKIP block.
(defun |Test::Builder|::pl-skip (self &optional reason &rest args)
       (declare (ignore self args))
       (let ((why (and reason (to-string (unbox reason)))))
         (incf *test-count*)
         (%test-record-row t t nil "skip" why)
         (%tap-out "ok ~A # skip~@[ ~A~]~%" *test-count* (%tap-skip-reason reason)))
       1)

;; ->is_passing: 1 while no assertion has failed, else 0.
(defun |Test::Builder|::pl-is_passing (self &rest args)
       (declare (ignore self args))
       (if (zerop *test-failures*) 1 0))

;; The assertion / output / plan METHODS (#3346): a module written on the
;; builder object -- Test::NoWarnings' END block runs `$TEST->ok($ok, $name)
;; || $TEST->diag(...)` -- reaches the SAME TAP layer the functions do, so the
;; counter, the plan and the failure count stay one.  Each drops the invocant.
(defun |Test::Builder|::pl-ok (self test &optional name &rest args)
       (declare (ignore self args))
       (%as-builder-method (pl-ok test name)))

(defun |Test::Builder|::pl-diag (self &rest args)
       (declare (ignore self))
       (apply #'pl-diag args)
       0)

(defun |Test::Builder|::pl-note (self &rest args)
       (declare (ignore self))
       (apply #'pl-note args)
       0)

;; ->plan with NO arguments returns (Test::Builder: `return unless $cmd`) --
;; Test::Pod's import calls `$Test->plan(@_)` with an empty import list.
(defun |Test::Builder|::pl-plan (self &rest args)
       (declare (ignore self))
       (when (%test-flat-values args)
         (apply #'pl-plan args)))

(defun |Test::Builder|::pl-cmp_ok (self got op expected &optional name &rest args)
       (declare (ignore self args))
       (%as-builder-method (pl-cmp_ok got op expected name)))

;; ->exported_to([PACKAGE]) (#4186): Test::Builder's Exported_To, the package
;; the TAP functions were exported to -- Test::Builder::Module's import (`use
;; Test::More`) records its caller (%test-module-imported), and a module
;; written on the builder sets it itself (Test::Pod's import).
(defun |Test::Builder|::pl-exported_to (self &optional pack &rest args)
       (declare (ignore self args))
       (when (and pack (%pcl-definedp pack))
         (setf *test-builder-exported-to* (to-string pack)))
       (or *test-builder-exported-to* (p-undef)))

;; ->maybe_regex(RE) (#4203): Test::Builder's own sub -- a qr// object passes
;; through; a `/RE/flags' or `m<d>RE<d>flags' string becomes `(?FLAGS)RE'
;; (RE alone when there are no flags) -- the reading Test::More's like uses
;; (%test-more-maybe-regex, #3436); anything else is undef.  Test::Warn's
;; warning_like calls it for every expected message.
(defun |Test::Builder|::pl-maybe_regex (self &optional re &rest args)
       (declare (ignore self args))
       (cond ((or (null re) (not (%pcl-definedp re))) (p-undef))
             ((p-regex-match-p (unbox re)) re)
             (t (multiple-value-bind (pat mods)
                    (%test-more-maybe-regex (to-string re))
                  (cond ((null pat) (p-undef))
                        ((plusp (length mods)) (format nil "(?~A)~A" mods pat))
                        (t pat))))))

(defun |Test::Builder|::pl-done_testing (self &rest args)
       (declare (ignore self))
       (apply #'pl-done_testing args))

;; ->current_test: the number of the last test run (a setter is not answered:
;; renumbering would desynchronise the TAP layer's own counter -- it dies
;; naming the gap, rule 12).
(defun |Test::Builder|::pl-current_test (self &rest args)
       (declare (ignore self))
       (when args
         (p-die "PCL: Test::Builder->current_test(N) (setting the counter) is not supported"))
       *test-count*)

;;; ----- #3823 / #3495: the state reads and the one-line delegations -------
;;; Measured against perl's Test::Builder 1.302199 (the method census is in
;;; docs/tap-assertion-audit.md "Test::Builder's methods").  Each is a read of
;;; state the TAP layer keeps or a call of the function Test::More's own sub
;;; delegates to; a method that would need NEW state stays absent (it dies
;;; naming itself) and is filed there.

;; ->parent (#3823): undef at the top level; inside a subtest the builder of
;; the enclosing stream.  PCL has ONE builder object, whose methods answer
;; the CURRENT stream (as perl's Test::Builder->new does inside a subtest), so
;; the answer is that object: its truth is what the census's callers ask
;; (Test::Warnings: "are we in a subtest?", Test::Needs the same).
(defun |Test::Builder|::pl-parent (self &rest args)
       (declare (ignore self args))
       (if (plusp *test-subtest-depth*) (%test-builder) (p-undef)))

;; ->expected_tests([N]) (#3823): the declared plan, 0 for none (no plan yet,
;; or no_plan); done_testing's count once it ran.  With N it IS plan(N).
(defun |Test::Builder|::pl-expected_tests (self &rest args)
       (declare (ignore self))
       (let ((n (%test-flat-values args)))
         (when n
           (let ((max (to-string (first n))))
             (unless (ppcre:scan "\\A\\+?\\d+\\z" max)
               (p-die (format nil "Number of tests must be a positive integer.  You gave it '~A'"
                              max)))
             (pl-plan (parse-integer max :start (if (char= (char max 0) #\+) 1 0))))))
       (if (and *test-planned* (not *test-no-plan*))
           (truncate (to-number *test-planned*))
           0))

;; ->level([N]): $Test::Builder::Level (1 unless a caller localized it).
(defun |Test::Builder|::pl-level (self &rest args)
       (declare (ignore self))
       (let ((n (%test-flat-values args)))
         (when (and n (%pcl-definedp (first n)))
           (%p-symref-scalar-set "Test::Builder::Level" (first n))))
       (or (%p-symref-scalar-value "Test::Builder::Level") (p-undef)))

;; Test::Builder's `our $Level = 1', at load.  A program that names the
;; variable has its cell already (p-defcell runs before the `use'), holding
;; undef: that is the cell to fill.
(unless (%pcl-definedp (%p-symref-scalar-value "Test::Builder::Level"))
  (%p-symref-scalar-set "Test::Builder::Level" 1))

;; ->in_todo: 1 while a $TODO is in force, else 0.  ->todo: its reason, or
;; undef (both read %current-todo, the rows' own TODO test).
;; ->todo_skip(WHY): ONE `not ok N # TODO & SKIP WHY` row, no `last` (#4884).
(defun |Test::Builder|::pl-todo_skip (self &optional reason &rest args)
       (declare (ignore self args))
       (%test-todo-skip-row (if reason (to-string (unbox reason)) ""))
       1)

(defun |Test::Builder|::pl-in_todo (self &rest args)
       (declare (ignore self args))
       (if (%current-todo) 1 0))

(defun |Test::Builder|::pl-todo (self &rest args)
       (declare (ignore self args))
       (or (%current-todo) (p-undef)))

;; ->details (#3495): one hash per row of the current stream -- ok, actual_ok,
;; name, type, reason, exactly the five fields perl gives (a failing TODO row
;; is ok 1 / actual_ok 0 / type "todo"; a skip row type "skip"; a subtest's
;; skip row carries the subtest's name).  ->summary: the ok fields.  Scalar
;; context: the number of rows.
(defun %test-results-list (fn)
  (if (eq *wantarray* t)
      (map 'vector fn *test-results*)
      (length *test-results*)))

(defun |Test::Builder|::pl-details (self &rest args)
       (declare (ignore self args))
       (%test-results-list
        (lambda (r)
          (destructuring-bind (ok actual name type reason) r
            (make-p-box (p-hash "ok" ok "actual_ok" actual "name" name
                                "type" type "reason" reason))))))

(defun |Test::Builder|::pl-summary (self &rest args)
       (declare (ignore self args))
       (%test-results-list #'first))

;; ->no_plan is plan('no_plan'); ->BAIL_OUT / ->BAILOUT is BAIL_OUT.
(defun |Test::Builder|::pl-no_plan (self &rest args)
       (declare (ignore self args))
       (pl-plan "no_plan"))

(defun |Test::Builder|::pl-BAIL_OUT (self &optional reason &rest args)
       (declare (ignore self args))
       (pl-BAIL_OUT (if reason (to-string reason) "")))

(defun |Test::Builder|::pl-BAILOUT (self &optional reason &rest args)
       (declare (ignore self args))
       (pl-BAIL_OUT (if reason (to-string reason) "")))

;; The assertions Test::More's own subs delegate to: is -> is_eq, isnt ->
;; isnt_eq, like / unlike (maybe_regex on a string pattern, whoever calls),
;; explain, subtest.
(defun |Test::Builder|::pl-is_eq (self got expected &optional name &rest args)
       (declare (ignore self args))
       (%as-builder-method (pl-is got expected name)))

(defun |Test::Builder|::pl-isnt_eq (self got expected &optional name &rest args)
       (declare (ignore self args))
       (%as-builder-method (pl-isnt got expected name)))

;; ->is_num / ->isnt_num: Test::Builder's numeric pair -- undef matches only
;; undef (an undef on either side is that test, with is's diagnostic), else
;; cmp_ok with == / !=.
(defun %test-builder-num (got expected name negated)
  (let ((got (test-to-scalar got)) (expected (test-to-scalar expected)))
    (if (or (test-undef-p got) (test-undef-p expected))
        (let ((both (and (test-undef-p got) (test-undef-p expected))))
          (if negated
              (pl-isnt got expected name)
              (if both (test-ok t name) (pl-is got expected name))))
        (pl-cmp_ok got (if negated "!=" "==") expected name))))

(defun |Test::Builder|::pl-is_num (self got expected &optional name &rest args)
       (declare (ignore self args))
       (%as-builder-method (%test-builder-num got expected name nil)))

(defun |Test::Builder|::pl-isnt_num (self got expected &optional name &rest args)
       (declare (ignore self args))
       (%as-builder-method (%test-builder-num got expected name t)))

(defun |Test::Builder|::pl-like (self got regex &optional name &rest args)
       (declare (ignore self args))
       (%as-builder-method (%test-like got regex name nil t)))

(defun |Test::Builder|::pl-unlike (self got regex &optional name &rest args)
       (declare (ignore self args))
       (%as-builder-method (%test-like got regex name t t)))

(defun |Test::Builder|::pl-explain (self &rest args)
       (declare (ignore self))
       (apply #'pl-explain args))

(defun |Test::Builder|::pl-subtest (self name code &rest args)
       (declare (ignore self))
       (apply #'pl-subtest name code args))

