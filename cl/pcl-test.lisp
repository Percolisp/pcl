;;;; Copyright (c) 2025-2026 the PCL authors
;;;; This is free software; you can redistribute it and/or modify it under the
;;;; same terms as the Perl 5 programming language system itself.
;;;; SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

;;; pcl-test.lisp - the KERNEL of PCL's test layer: it counts and writes TAP.
;;;
;;; A PCL extension (docs/extensions.md), loaded by builtin::load_extension from
;;; lib/Test/Builder.pm and perl-tests/t/test.pl, and by the measuring runners.
;;; The boundary to Perl: docs/tap-assertion-audit.md "The boundary".

(in-package :pcl)

;;; ─── THE KERNEL'S STATE: ONE HUB PER TAP STREAM (s555ae, #7671) ────────────
;;; This file is the KERNEL of the test layer and exports nothing: no name of
;;; it is a Perl sub of any package.  Perl reaches it through `builtin::tap_*'
;;; (the table at the end of the file), and it has two customers:
;;;   - perl's t/test.pl: the stub perl-tests/t/test.pl binds the first family
;;;     (builtin::tap_ok, tap_is ..) into `main';
;;;   - lib/Test/Builder.pm (and lib/Test/More.pm over it): real Perl files over
;;;     the second family (builtin::tap_hub_*), whose first argument is the
;;;     builder's hub.
;;; What used to be a set of counters is one TAP-HUB: the numbering, the plan,
;;; the rows and the TODO state of ONE stream, as Test2::Hub holds them.  A
;;; subtest and a second builder (Test::Builder->create) have a hub each.
(defstruct tap-format
  "How a stream is written (Test::Builder::Formatter): the handles a program SET
   with output / failure_output / todo_output (0 1 2; NIL = the layer's own
   stream) and the three switches.  A subtest shares its parent's."
  (handles (vector nil nil nil))
  no-numbers no-header no-diag)

(defstruct tap-hub
  (count 0) (planned nil) (no-plan nil) (failures 0) (skipped 0) (todo 0)
  ;; Test::Builder's Test_Results (#3495): one entry per row, (OK ACTUAL-OK
  ;; NAME TYPE REASON).  Written ONLY by %test-record-row.
  (results (make-array 0 :adjustable t :fill-pointer 0))
  (indent "")                           ; four spaces per nested subtest (#1576)
  (format (make-tap-format))
  (parent nil) (name nil)
  (id nil)                              ; its Perl handle, once one was asked (%tap-hub-handle-of)
  (done-testing nil)                    ; `FILE line N' of the first done_testing
  (passing t) (ended nil) (no-ending nil)
  (skip-all nil)                        ; the reason once skip_all ended it
  (bailed nil)
  (todo-stack '())                      ; todo_start's messages, newest first
  (todo-outside nil))                   ; made while a TODO was in force

(defvar *tap-hub* (make-tap-hub)
  "The hub of the CURRENT stream: the program's, or the running subtest's.")

(define-symbol-macro *tap-indent* (tap-hub-indent *tap-hub*))
(define-symbol-macro *test-count* (tap-hub-count *tap-hub*))
(define-symbol-macro *test-planned* (tap-hub-planned *tap-hub*))
(define-symbol-macro *test-no-plan* (tap-hub-no-plan *tap-hub*))
(define-symbol-macro *test-failures* (tap-hub-failures *tap-hub*))
(define-symbol-macro *test-skipped* (tap-hub-skipped *tap-hub*))
(define-symbol-macro *test-todo* (tap-hub-todo *tap-hub*))
(define-symbol-macro *test-results* (tap-hub-results *tap-hub*))
(define-symbol-macro *tap-handles* (tap-format-handles (tap-hub-format *tap-hub*)))

(defvar *tap-builder* nil
  "T once lib/Test/Builder.pm has loaded: the run is a Test::Builder program's
   (its row escapes, its ending and exit status, #3651); NIL = t/test.pl's.")

(defvar *tap-todo* :main
  "The TODO in force for the line being written: :MAIN = ask main's $TODO
   (t/test.pl's rule); else the reason string a builder call found, or NIL.")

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
   program loads lib/Test/Builder.pm, as Test::Builder dups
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
    (finish-output (%p-program-stdout))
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
          (gethash (%p-program-stdout) *p-autoflush-handles*) t)))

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
      ((or (%current-todo) (tap-hub-todo-outside *tap-hub*))
       (values (or (svref *tap-handles* 2) out) :todo))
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
       *tap-builder*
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
  "A DIAGNOSTIC line (#6140): `diag', a failing row's lines, the ending's.
   None once the program said ->no_diag(1)."
  (unless (tap-format-no-diag (tap-hub-format *tap-hub*))
    (%tap-write :diag control args)))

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
(defvar *last-test-name* nil
  "Description of the last assertion that ran. Used by the exit hook for crash
   localization: when a file aborts mid-run, this names the last test that
   completed, so the next assertion (~test *test-count*+1) is the crash site.")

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

;;; curr_test() - provided here (not as a stub in test.pl) so it reads the
;;; real *test-count* counter that %tpl-ok/%tpl-is/etc. maintain.
(defun %tpl-curr_test (&optional n)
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

;;; skip_all(reason)
;;; Defined BEFORE %tpl-plan: `plan(skip_all => …)` calls it (perl's t/test.pl
;;; does the same), and a forward reference would be a load-time style-warning.
(defun %tpl-skip_all (&optional reason)
  (%tap-out "1..0~@[ # Skip ~A~]~%" reason)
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
  "The integer of the plan count V."
  (values (truncate (to-number v))))

(defun %test-plan-unknown (args)
  "A plan() form nothing knows dies with Test::Builder's text."
  (p-die (format nil "plan() doesn't understand ~{~A~^ ~}"
                 (loop for a in args repeat 2
                       when (%pcl-definedp a) collect (to-string a)))))

;;; plan(N) or plan(tests => N) or plan(skip_all => REASON) or plan('no_plan')
(defun %tpl-plan (&rest args)
  (when (and *tap-builder* (or *test-planned* *test-no-plan*))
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
         (when skip-reason (%tpl-skip_all skip-reason))   ; exits
         (unless tests-value
           (%test-plan-unknown args))
         (setf *test-planned* (%test-plan-count tests-value))
         (%tap-out "1..~A~%" *test-planned*)))
      ;; No recognized form.  The plan is the count the whole file is judged
      ;; against, so a silent fall-through here means the run publishes TAP
      ;; nobody can check — exactly the shape task #202 exists to remove.
      (t (%test-plan-unknown args)))))

;;; done_testing() or done_testing(N), as perl's t/test.pl has it: `1..N' (the
;;; rows run, or N), unconditionally.  Test::Builder's is lib/Test/Builder.pm's.
(defun %tpl-done_testing (&optional n)
  (let ((count (if n (%test-plan-count (unbox n)) *test-count*)))
    (%tap-out "1..~A~%" count)
    (setf *test-planned* count)))

;;; BAIL_OUT(reason)
(defun %tpl-BAIL_OUT (reason)
  (%tap-out "Bail out!  ~A~%" reason)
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
  "Return the active $TODO reason string, or NIL.
   A builder call has looked it up already (*tap-todo*, %with-tap-hub).
   In t/test.pl's personality test files mark known-broken tests with `local
   $TODO = \"reason\"` (or `local $::TODO`).  Both resolve to the symbol $TODO in
   package main (perl-tests run in main), so reading that symbol's dynamic value
   here lets the harness honor TODO without any codegen change.
   Generated code is read under (readtable-case :invert), so the interned
   symbol's NAME is the inverted \"$todo\" -- look that up via the same
   %pcl-invert-case transform every runtime name-builder uses (the literal
   \"$TODO\" fallback keeps this correct if the readtable ever reverts).
   When the binding is out of scope the symbol holds its defvar'd undef box,
   which test-undef-p rejects."
  (unless (eq *tap-todo* :main)
    (return-from %current-todo *tap-todo*))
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
   the display string or NIL; DIRECTIVE NIL or its text (` # TODO why').  The
   number is left out under ->use_numbers(0)."
  (let ((number (if (tap-format-no-numbers (tap-hub-format *tap-hub*)) nil *test-count*)))
    (if (or (null name) (not *tap-builder*))
        (%tap-out "~A~@[ ~A~]~@[ - ~A~]~@[~A~]~%" verb number name directive)
        (let* ((pieces (%tap-name-pieces name))
               (first (car pieces))
               (fast (and pass (null directive) (null (cdr pieces))
                          (not (find #\# first)))))
          (when (or (find #\# first)
                    (and (not fast) (plusp (length first))
                         (char= (char first (1- (length first))) #\\)))
            (setf first (%tap-escape-name first)))
          (%tap-out "~A~@[ ~A~] - ~A~@[~A~]~%" verb number first directive)
          (dolist (more (cdr pieces))
            (%tap-out "# ~A~%" more))))))

(defun %tap-skip-reason (reason)
  "A skip / todo_skip REASON as the row prints it: in the Test::Builder
   personality `$why ||= \"\"' and every newline continued as `\\n# '
   (Test::Builder::skip / todo_skip), NIL for an empty one; else the text."
  (if *tap-builder*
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
(defvar *tap-frame* 0
  "The call frame of the assertion being reported (%with-tap-hub): its caller is
   perl's `caller($Level)' from the Test::Builder method that asked.")

(defun %tap-caller-location ()
  "(values FILE LINE) of the row's caller; LINE NIL when no location was
   recorded (a program built without line tracking)."
  (multiple-value-bind (file line)
      (if (plusp *tap-frame*)
          (%p-frame-location *tap-frame*)
          (values (%p-src-file-name) *p-src-line*))
    (values file (and (integerp line) (plusp line) line))))

(defun %tap-failure-diag (name todo diag)
  "The lines after a failing row NAME (the display string or NIL); TODO true
   inside a TODO; DIAG the assertion's own lines."
  (let ((perl-streams (eq (%tap-diag-mode) :stderr)))
    (when (and perl-streams *tap-builder*)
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
        (%tap-row (if pass "ok" "not ok") dn
                  (format nil " # TODO~@[ ~A~]" (and (plusp (length todo)) todo)) pass)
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
(defun %tpl-ok (test &optional name)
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
(defun %tpl-is (got expected &optional name)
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
(defun %tpl-isnt (got expected &optional name)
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
;;; harness must too.  Test::More reads a string pattern DIFFERENTLY (#3436);
;;; that reading is Perl, in lib/Test/Builder.pm (maybe_regex), and never comes
;;; here.  See docs/tap-assertion-audit.md §like-string-patterns.
(defun %test-regex-pattern-text (regex)
  "The pattern text of REGEX (a qr// match object or a plain pattern string)."
  (let ((rx (unbox regex)))
    (if (p-regex-match-p rx) (p-regex-match-pattern rx) (to-string regex))))

(defun %test-regex-match-p (got-str regex)
  "T/NIL: does GOT-STR match REGEX (t/test.pl's `like' and `cmp_ok')?  SIGNALS
   whatever the scanner signals — the CALLER must decide what an unusable
   pattern means, because silently turning a scanner error into a verdict is how
   `unlike` became an assertion that could not fail (task #202)."
  (let ((rx (unbox regex)))
    (if (p-regex-match-p rx)
        (let ((scanner (%pcl-create-scanner
                        (p-regex-match-pattern rx)
                        (build-ppcre-options (p-regex-match-modifiers rx)))))
          (if (ppcre:scan scanner got-str) t nil))
        (if (ppcre:scan (to-string regex) got-str) t nil))))

(defun %test-like (got regex name negated)
  "Body of like (NEGATED nil) and unlike (NEGATED t) — one matcher, one
   error policy: an unusable pattern is NOT a verdict in either direction."
  (let* ((got (test-to-scalar got))
         (got-str (if got (to-string got) ""))
         (pattern (%test-regex-pattern-text regex))
         (err nil)
         (matched (handler-case (%test-regex-match-p got-str regex)
                    (error (e) (setf err e) nil))))
    (%test-like-verdict got pattern name negated matched err)))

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
(defun %tpl-like (got regex &optional name)
  (%test-like got regex name nil))

;;; unlike(got, regex, name)
(defun %tpl-unlike (got regex &optional name)
  (%test-like got regex name t))

;;; cmp_ok(got, op, expected, name) of perl's t/test.pl, which evaluates
;;; `$got $op $expect' in a string eval, so its operator set is whatever perl
;;; parses.  Ours is a CLOSED set of the runtime's own operators -- each one asks
;;; overloading, NaN and undef by itself -- with a loud last arm (rule 12): an
;;; operator outside it is a `not ok' row NAMING it.  Test::More's cmp_ok is Perl
;;; (lib/Test/Builder.pm) and never comes here.
(defun %tpl-compare (got op expected)
  "The verdict of `GOT OP EXPECTED'.  A second value, a STRING, says why the
   claim could not be evaluated."
  (macrolet ((ops (&rest table)
               `(cond ,@(loop for (name fn) in table
                              collect `((string= op ,name) (p-true-p (,fn got expected))))
                      ((or (string= op "=~") (string= op "!~"))
                       (handler-case
                           (let ((m (%test-regex-match-p (to-string got) expected)))
                             (if (string= op "=~") m (not m)))
                         (error (e) (values nil (format nil "Unusable regex: ~A" e)))))
                      (t (values nil (format nil "cmp_ok() cannot evaluate the operator '~A'" op))))))
    (ops ("==" p-==) ("!=" p-!=) ("<" p-<) (">" p->) ("<=" p-<=) (">=" p->=) ("<=>" p-<=>)
         ("eq" p-str-eq) ("ne" p-str-ne) ("lt" p-str-lt) ("gt" p-str-gt)
         ("le" p-str-le) ("ge" p-str-ge) ("cmp" p-str-cmp))))

(defun %tpl-cmp_ok (got op expected &optional name)
  (let* ((got (test-to-scalar got))
         (expected (test-to-scalar expected))
         (op (to-string (unbox op))))
    (multiple-value-bind (pass problem) (%tpl-compare got op expected)
      (if (and pass (not problem))
          (test-ok t name)
          (apply #'test-ok nil name
                 (format nil "     got: ~A" (test-quote-value got))
                 (format nil "expected: ~A ~A" op (test-quote-value expected))
                 (when problem (list (format nil "    ~A" problem))))))))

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

;;; builtin::tap_deep(GOT, EXPECTED): Test::More's _deep_check for its
;;; is_deeply / eq_array / eq_hash / eq_set.  The empty list when the two are
;;; deeply equal, else ONE string: _format_stack's text, the path to the first
;;; difference (#6157).
(defun %tap-deep (got expected)
  (let ((*test-deep-stack* nil) (*test-deep-seen* nil))
    (if (%test-deep-check got expected)
        (%p-empty-list)
        (format nil "~{~A~%~}"
                (%test-deep-diag (or (reverse *test-deep-stack*)
                                     (list (list "" nil got expected))))))))

;;; use_ok(module, ...) / require_ok(module) — these must ACTUALLY load the
;;; module; nothing else in the pipeline does.  The transpiler resolves a
;;; LITERAL `use Foo` at compile time, but `use_ok('Foo')` is an ordinary
;;; funcall it never sees (nothing under Pl/ mentions either name), so the old
;;; "already loaded, report success" shortcut was a silent lie: every
;;; require_ok/use_ok in every suite passed while the module stayed unloaded,
;;; and each later row that used it failed with no visible cause.  Found via
;;; Capture-Tiny's 01-Capture-Tiny.t, where require_ok said ok and the eight
;;; can_ok rows behind it all said "method(s) not found" (task #199).
(defun %test-load-module (name &key import-args (do-import t) version)
  "Load NAME as `use`/`require` would.  A path-ish NAME ('t/lib/Foo.pm') goes
   through p-require-file, a bareword through p-use — matching Test::More,
   which accepts both."
  (if (or (find #\/ name) (and (> (length name) 3)
                               (string= ".pm" name :start2 (- (length name) 3))))
      (p-require-file name)
      (p-use name :import-args import-args :do-import do-import
             :into *pcl-current-package* :version version)))

(defun %tpl-use_ok (module &rest args)
  (declare (ignore args))
  (let* ((name (to-string (unbox module)))
         (desc (format nil "use ~A;" name)))
    (handler-case
        (progn (%test-load-module name :import-args :default)
               (test-ok t desc))
      (error (e)
        (test-ok nil desc
                 (format nil "    Tried to use '~A'." name)
                 (format nil "    Error:  ~A" e))))))

(defun %tpl-require_ok (module)
  (let* ((name (to-string (unbox module)))
         (desc (format nil "require ~A;" name)))
    (handler-case
        (progn (%test-load-module name :do-import nil) (test-ok t desc))
      (error (e)
        (test-ok nil desc
                 (format nil "    Tried to require '~A'." name)
                 (format nil "    Error:  ~A" e))))))

;;; can_ok(object, methods...)
;;; Test::More: the class is `ref $proto || $proto`, the description names the
;;; single method when there is exactly one, and the two degenerate calls —
;;; empty invocant, no methods — are FAILURES with their own diagnostics
;;; (`can_ok('Foo')` used to emit "->can(...)" with an empty "method(s) not
;;; found:" list, which named neither the class nor the mistake).
(defun %test-can-ok-class (object)
  (let ((r (to-string (p-ref object))))
    (if (plusp (length r)) r (to-string (unbox object)))))

(defun %tpl-can_ok (object &rest methods)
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
;;; `perl` answers (probed s374).  One deliberate difference from Dumper:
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
;;; so `note explain $x' prints the word (#7445); a dump ends in the newline
;;; Dumper writes, which `note' and `diag' drop.
(defun %tap-explain (&rest args)
  "builtin::tap_explain(LIST): the list Test::Builder::explain answers."
  (map 'vector
       (lambda (a)
         (let ((inner (if (p-box-p a) (p-box-value a) a)))
           (if (%dumper-ref-p inner)
               (let ((*dumper-seen* nil))
                 (format nil "~A~%" (%dumper-value a 0 "$VAR1")))
               a)))
       (p-flatten-args args)))

;;; pass(name)
(defun %tpl-pass (&optional name)
  (test-ok t name))

;;; fail(name)
(defun %tpl-fail (&optional name)
  (test-ok nil name))

;;; skip(reason, count)
;;; Prints skip lines then throws to exit the SKIP: { } labeled block.
;;; This mirrors Perl's Test::More which calls (last SKIP) from inside skip().
(defun %tpl-skip (reason &optional (count 1))
  (let ((n (truncate (to-number count)))
        (r (to-string (unbox reason))))
    (dotimes (i n)
      (incf *test-count*)
      (%test-record-row t t nil "skip" r)
      (%tap-out "ok ~A # skip~@[ ~A~]~%" *test-count* (%tap-skip-reason reason))))
  (p-last-dynamic SKIP))

;;; Helper: split string (must be before %tpl-diag/%tpl-note which use it)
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
  "Write MSG as comment lines of KIND; none once the program said ->no_diag(1)."
  (when (tap-format-no-diag (tap-hub-format *tap-hub*))
    (return-from %tap-comment-text nil))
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

(defun %tpl-diag (&rest args)
  (%tap-comment args :diag))

(defun %tpl-note (&rest args)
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
   the plan's count."
  (let ((extra (- count plan)))
    (unless (zerop extra)
      (%tap-diag "# Looks like you planned ~A test~:P but ran ~A.~%" plan count))
    (when (plusp failed)
      (%tap-diag "# Looks like you failed ~A test~:P of ~A~:[~; run~].~%"
                 failed count (/= extra 0)))
    (cond ((plusp failed) (min failed 254))
          ((/= extra 0) 255)
          ((tap-hub-passing *tap-hub*) 0)
          (t (%tap-diag "# All assertions passed, but errors were encountered.~%")
             255))))

(defun %test-builder-root-ending (root top real)
  "%test-builder-ending for the stream ROOT, its lines written as TOP's.  A plan
   of 0 (`done_testing' or no_plan with no row) is no plan here: perl says
   nothing about it, and the run fails."
  (let* ((used (or (tap-hub-planned root) (tap-hub-no-plan root)
                   (plusp (tap-hub-count root)) (plusp (tap-hub-failures root))))
         (count (tap-hub-count root))
         (failed (tap-hub-failures root)))
    (%tap-hub-finalize root)
    (let ((plan (tap-hub-planned root)) (*tap-hub* top))
      (cond
        ((not used) nil)
        ((and (zerop count) (zerop failed) (eql plan 0)) (if (plusp real) real 255))
        ((null plan)
         (%tap-diag "# Tests were run but no plan was declared and done_testing() was not seen.~%")
         (cond ((plusp real) (%test-builder-exited real count))
               ((plusp failed) (min failed 254))
               (t 254)))
        ((plusp real) (%test-builder-exited real count))
        ((zerop count) (%tap-diag "# No tests run!~%") 255)
        (t (%test-builder-plan-verdict plan count failed))))))

(defun %test-builder-ending (real)
  "The end of a Test::Builder run (Test2::API's set_exit, then Test::Builder's
   _ending): its closing lines, and the exit status it asks for (NIL = leave the
   status alone).  REAL = %test-entry-status.  The verdict is the OUTERMOST
   stream's; a subtest the program left by `exit' is still open here and only
   indents the lines, as in perl."
  (let* ((top *tap-hub*)
         (root (loop for h = top then (tap-hub-parent h)
                     while (tap-hub-parent h) finally (return h)))
         (*tap-frame* 0)
         (*tap-todo* nil))
    (cond
      ((or (tap-hub-no-ending root) (tap-hub-bailed root) (tap-hub-skip-all root)) nil)
      (t
       (unless (eq top root)
         (let ((*tap-hub* root))
           (%tap-diag "# Test ended with extra hubs on the stack!~%")))
       (let ((new (%test-builder-root-ending root top real)))
         (if (eq top root) new 255))))))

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
                 (new (if *tap-builder*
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
          ;; PCL-EXIT it is a line for the RUNNERS (#6140): a Test::Builder program
          ;; gets it on their single stream only (PCL_TAP_DIAG=stdout), never on
          ;; the streams perl writes.
          (when (and *test-planned* (< *test-count* *test-planned*)
                     (or (not *tap-builder*) (eq (%tap-diag-mode) :stdout)))
            (%tap-diag "# PCL-INCOMPLETE last=~A planned=~A desc=~A~%"
                       *test-count* *test-planned* (or *last-test-name* "?"))
            (force-output))))
      *end-blocks*)

;;; skip_without_dynamic_extension(module, count)
;;; Perl's t/test.pl asks %Config whether the extension was BUILT and skips
;;; only then.  PCL used to skip unconditionally — a claim about the
;;; environment it never checked, and a false one for any module PCL can in
;;; fact load (`IO` resolves to lib/IO.pm, so readline.t's four rows were
;;; skipped on a false premise while Devel::Peek's two really are missing).
;;; Ask the loader, which is our %Config.
(defun %tpl-skip_without_dynamic_extension (module &optional (count 1))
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
      (%tpl-skip (format nil "~A was not built" mod) count))))

;;; next_test()
;;; Perl test.pl: allocate and return the next test number.
;;; Useful when a test block prints "ok N" directly rather than calling ok/is.
(defun %tpl-next_test (&rest args)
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
(defun %tpl-which_perl (&rest args)
  (declare (ignore args))
  (let* ((x (and (boundp '|$^X|)
                 (pcl:to-string (pcl:unbox (symbol-value '|$^X|)))))
         (forced-real (equal (sb-ext:posix-getenv "PCL_FRESH_PERL") "real"))
         (pclperl (and (not forced-real) (sb-ext:posix-getenv "PCLPERL")))
         (chosen (if (and pclperl (plusp (length pclperl))) pclperl x)))
    (unless (and chosen (plusp (length chosen)))
      (error "which_perl(): no interpreter resolved — $^X names none"))
    (pcl:make-p-box chosen)))

;;; _qq(val) — Perl test.pl helper: wrap a value in double-quotes for display.
;;; e.g., _qq("hello") → '"hello"'
(defun %tpl-_qq (&rest args)
  (let* ((raw (if args (car args) pcl::*p-undef*))
         (s   (if (eq raw pcl::*p-undef*) nil (pcl:to-string raw))))
    (pcl:make-p-box
     (if (null s) "undef" (format nil "\"~A\"" s)))))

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

;;; ─── THE BUILDER FAMILY: what lib/Test/Builder.pm is written over ─────────
;;; Every entry takes the builder's HUB HANDLE first -- undef for the singleton
;;; (Test::Builder->new), whose stream is the current one, or the number
;;; tap_new_hub answered for a `create'd builder or a child -- and, where a line
;;; may be written, $Test::Builder::Level and the builder's Exported_To.
;;; The Perl side decides what a method means; these write and count.
(defvar *tap-hubs* (make-hash-table)
  "Hub handle (an integer) -> TAP-HUB, for the hubs a Perl object names.")

(defun %tap-find-hub (h)
  (let ((v (unbox h)))
    (if (%pcl-definedp v)
        (or (gethash (truncate (to-number v)) *tap-hubs*)
            (error "PCL internal: no TAP hub ~A" (to-string v)))
        *tap-hub*)))

(defun %tap-hub-handle-of (hub)
  "HUB's handle, given at the first asking."
  (or (tap-hub-id hub)
      (let ((id (1+ (hash-table-count *tap-hubs*))))
        (setf (gethash id *tap-hubs*) hub
              (tap-hub-id hub) id))))

(defun %tap-hub-parent-handle (h)
  "builtin::tap_hub_parent(HUB): the enclosing stream's handle, undef at the top."
  (let ((up (tap-hub-parent (%tap-find-hub h))))
    (if up (%tap-hub-handle-of up) (p-undef))))

(defun %tap-new-hub (parent name)
  "builtin::tap_new_hub(PARENT, NAME): a new hub's handle.  PARENT true: a
   subtest's, below the CURRENT hub, sharing its format; else a stream of its
   own (Test::Builder->create)."
  (let* ((up (and (p-true-p parent) *tap-hub*))
         (hub (make-tap-hub :parent up
                            :name (test-display-value name))))
    (when up
      (setf (tap-hub-indent hub) (concatenate 'string (tap-hub-indent up) "    ")
            (tap-hub-format hub) (tap-hub-format up)))
    (%tap-hub-handle-of hub)))

(defun %tap-hub-child (h name)
  "builtin::tap_hub_child(HUB, NAME): a subtest's hub below HUB."
  (let ((*tap-hub* (%tap-find-hub h)))
    (%tap-new-hub 1 name)))

(defun %tap-set-hub (h)
  "builtin::tap_set_hub(HUB): make HUB the current stream; undef = the parent
   of the current one.  A subtest's push and pop."
  (setf *tap-hub*
        (if (%pcl-definedp h)
            (%tap-find-hub h)
            (or (tap-hub-parent *tap-hub*)
                (error "PCL internal: the outermost TAP hub has no parent"))))
  1)

;;; THE TODO OF A LINE (Test::Builder's _add_ts_hooks and todo_start): the
;;; newest todo_start of the hub, else $TODO of the package that called the
;;; assertion, else $TODO of the package the builder was exported to.
(defvar *tap-todo-name* (cons nil nil)
  "The last package asked and its `PKG::TODO', so a row builds no string.")

(defun %tap-package-todo (pkg)
  "The text of $PKG::TODO when it is defined and not empty, else NIL."
  (unless (eq pkg (car *tap-todo-name*))
    (setf *tap-todo-name* (cons pkg (concatenate 'string pkg "::TODO"))))
  (let ((v (%p-symref-scalar-value (cdr *tap-todo-name*))))
    (when (%pcl-definedp v)
      (let ((s (to-string v)))
        (and (plusp (length s)) s)))))

(defun %tap-todo-for (hub exported)
  (cond ((tap-hub-todo-stack hub) (car (tap-hub-todo-stack hub)))
        ((%tap-package-todo (if (plusp *tap-frame*) (%p-frame-slot *tap-frame* 0) "main")))
        ((%pcl-definedp exported) (%tap-package-todo (to-string exported)))))

(defun %tap-frame-at (level)
  "The call frame whose caller is perl's caller at LEVEL ($Test::Builder::Level),
   counted from the Perl method running now; the outermost when there are fewer
   (Test2's context `fudge')."
  (let ((depth *pcl-sub-call-depth*))
    (if (plusp depth)
        (max 1 (min depth (- depth (truncate (to-number level)))))
        0)))

(defmacro %with-tap-hub ((h level exported) &body body)
  "BODY with HUB current, and the place and the TODO of the assertion found."
  `(let* ((*tap-hub* (%tap-find-hub ,h))
          (*tap-frame* (%tap-frame-at ,level))
          (*tap-todo* (%tap-todo-for *tap-hub* ,exported)))
     ,@body))

(defun %tap-number-name-p (name)
  "Test::Builder::ok's `0 + $name && $name =~ /^[\\d\\s]+$/'."
  (and (plusp (length name))
       (every (lambda (c) (or (digit-char-p c)
                              (member c '(#\Space #\Tab #\Newline #\Return #\Page))))
              name)
       (not (zerop (to-number name)))))

(defun %tap-hub-ok (h level exported test name)
  "builtin::tap_hub_ok(HUB, LEVEL, EXPORTED, TEST, NAME): one row and, when it
   fails, its `Failed test' header.  1 / 0."
  (%with-tap-hub (h level exported)
                 (let ((pass (p-true-p test)) (shown (test-display-value name)))
                   (when (and shown (eq (%tap-diag-mode) :stderr) (%tap-number-name-p shown))
                     (%tap-comment-text
                      (format nil "    You named your test '~A'.  You shouldn't use numbers for your test names.~%    Very confusing." shown)
                      :diag))
                   (test-ok pass shown)
                   (if pass 1 0))))

(defun %tap-hub-comment (h level exported kind text)
  "builtin::tap_hub_comment(HUB, LEVEL, EXPORTED, KIND, TEXT): KIND `diag',
   `note', or `row' -- a failing row's own lines, which the runners' single
   stream leaves out inside a TODO (%tap-failure-diag)."
  (%with-tap-hub (h level exported)
                 (let ((kind (to-string kind)) (text (to-string text)))
                   (cond
                     ((string= kind "note") (%tap-comment-text text :out))
                     ((not (member kind '("diag" "row") :test #'string=))
                      (error "PCL internal: a TAP comment of kind ~S" kind))
                     ((and (string= kind "row") *tap-todo* (eq (%tap-diag-mode) :stdout)))
                     (t (%tap-comment-text text :diag))))
                 0))

(defun %tap-hub-skip (h level exported why name todo-skip)
  "builtin::tap_hub_skip(HUB, LEVEL, EXPORTED, WHY, NAME, TODO_SKIP): the row of
   ->skip, or of ->todo_skip when TODO_SKIP is true."
  (%with-tap-hub (h level exported)
                 (let* ((why (to-string (unbox why)))
                        (shown (%tap-skip-reason why))
                        (todo-skip (p-true-p todo-skip)))
                   (incf *test-count*)
                   (%test-record-row t (not todo-skip) (test-display-value name)
                                     (if todo-skip "todo_skip" "skip")
                                     (if todo-skip why shown))
                   (%tap-row (if todo-skip "not ok" "ok") nil
                             (format nil " # ~:[skip~;TODO & SKIP~]~@[ ~A~]"
                                     (or todo-skip *tap-todo*) shown)))
                 1))

(defun %tap-hub-plan (h what reason)
  "builtin::tap_hub_plan(HUB, PLAN, REASON): set and print the plan -- a count,
   `NO PLAN', or `SKIP' with its reason."
  (let* ((*tap-hub* (%tap-find-hub h))
         (what (to-string (unbox what)))
         (quiet (tap-format-no-header (tap-hub-format *tap-hub*))))
    (when (and (or *test-planned* (tap-hub-skip-all *tap-hub*)) (not *test-no-plan*))
      (p-die "You cannot change the plan"))
    (cond
      ((string= what "NO PLAN") (setf *test-no-plan* t))
      ((string= what "SKIP")
       (let ((why (if (p-true-p reason) (to-string (unbox reason)) "")))
         (setf (tap-hub-skip-all *tap-hub*) (if (plusp (length why)) why "1"))
         (unless quiet
           (%tap-out "1..0 # SKIP~@[ ~A~]~%"
                     (and (plusp (length why)) (string-right-trim '(#\Newline) why))))))
      (t
       (setf *test-planned* (values (truncate (to-number what)))
             *test-no-plan* nil)
       (unless quiet
         (%tap-out "1..~A~%" *test-planned*))))
    1))

(defun %tap-hub-finalize (hub)
  "Test2::Hub::finalize: a no_plan stream's plan is printed; the stream ended."
  (let ((*tap-hub* hub))
    (unless (tap-hub-ended hub)
      (when *test-no-plan*
        (%tap-hub-plan nil *test-count* nil))
      (setf (tap-hub-ended hub) t))))

(defun %tap-hub-passing-p (hub)
  "Test2::Hub::is_passing."
  (let ((plan (tap-hub-planned hub)) (count (tap-hub-count hub)))
    (setf (tap-hub-passing hub)
          (and (tap-hub-passing hub)
               (zerop (tap-hub-failures hub))
               (or (and (tap-hub-skip-all hub) t)
                   (if (tap-hub-ended hub)
                       (and (plusp count) plan (= count plan))
                       (or (null plan) (<= count plan))))))))

;;; builtin::tap_hub_state(HUB, FIELD [, VALUE]): a CLOSED set of fields, read
;;; and written by the builder's methods; an unknown one dies (rule 12).
(defun %tap-hub-set-count (n)
  "->current_test(N): renumber, and grow or cut the recorded rows with it."
  (setf *test-count* n)
  (loop while (< (fill-pointer *test-results*) n)
        do (vector-push-extend (list 1 (p-undef) (p-undef) "unknown"
                                     "incrementing test number")
                               *test-results*))
  (setf (fill-pointer *test-results*) n))

(defun %tap-hub-flag (get set args)
  (when args (funcall set (p-true-p (first args))))
  (if (funcall get) 1 0))

(defmacro %tap-flag (place args)
  `(%tap-hub-flag (lambda () ,place) (lambda (v) (setf ,place v)) ,args))

(defun %tap-hub-state (h field &rest args)
  (let* ((*tap-hub* (%tap-find-hub h)) (hub *tap-hub*)
         (fmt (tap-hub-format hub))
         (field (to-string field))
         (v (first args)))
    (flet ((is (name) (string= field name)))
      (cond
        ((is "count") (when args (%tap-hub-set-count (truncate (to-number v)))) *test-count*)
        ((is "plan") (cond ((tap-hub-skip-all hub) "SKIP")
                           (*test-no-plan* "NO PLAN")
                           (*test-planned*)
                           (t (p-undef))))
        ((is "failed") (when args (setf *test-failures* (truncate (to-number v)))) *test-failures*)
        ((is "passing")
         (when args (setf (tap-hub-passing hub) (p-true-p v)))
         (if (%tap-hub-passing-p hub) 1 0))
        ((is "skip_all") (or (tap-hub-skip-all hub) (p-undef)))
        ((is "nested") (if (tap-hub-parent hub) 1 0))
        ((is "name") (or (tap-hub-name hub) (p-undef)))
        ((is "ended") (if (tap-hub-ended hub) 1 0))
        ((is "done_testing")
         (when args (setf (tap-hub-done-testing hub) (to-string v)))
         (or (tap-hub-done-testing hub) (p-undef)))
        ((is "finalize") (%tap-hub-finalize hub) 1)
        ((is "todo_outside") (%tap-flag (tap-hub-todo-outside hub) args))
        ((is "no_ending") (%tap-flag (tap-hub-no-ending hub) args))
        ((is "no_header") (%tap-flag (tap-format-no-header fmt) args))
        ((is "no_diag") (%tap-flag (tap-format-no-diag fmt) args))
        ((is "no_numbers") (%tap-flag (tap-format-no-numbers fmt) args))
        ((is "reset")
         (setf *test-count* 0 *test-planned* nil *test-no-plan* nil *test-failures* 0
               *test-skipped* 0 *test-todo* 0 (tap-hub-passing hub) t
               (tap-hub-ended hub) nil (tap-hub-skip-all hub) nil (tap-hub-bailed hub) nil
               (tap-hub-done-testing hub) nil
               (fill-pointer *test-results*) 0
               *test-original-pid* (sb-posix:getpid))
         1)
        (t (error "PCL internal: no TAP hub field ~S" field))))))

(defun %tap-hub-todo (h level exported)
  "builtin::tap_hub_todo(HUB, LEVEL, EXPORTED): the TODO in force, or undef."
  (%with-tap-hub (h level exported)
                 (or *tap-todo* (p-undef))))

(defun %tap-hub-todo-push (h message)
  "builtin::tap_hub_todo_push(HUB, MESSAGE): todo_start.  An undef MESSAGE is
   todo_end's pop, which answers whether there was one."
  (let ((hub (%tap-find-hub h)))
    (cond ((%pcl-definedp message)
           (push (to-string message) (tap-hub-todo-stack hub))
           1)
          ((tap-hub-todo-stack hub) (pop (tap-hub-todo-stack hub)) 1)
          (t 0))))

(defun %tap-hub-details (h)
  "builtin::tap_hub_details(HUB): one hash per row -- ok, actual_ok, name, type,
   reason, exactly perl's five fields (#3495)."
  (map 'vector
       (lambda (r)
         (destructuring-bind (ok actual name type reason) r
           (make-p-box (p-hash "ok" ok "actual_ok" actual "name" name
                               "type" type "reason" reason))))
       (tap-hub-results (%tap-find-hub h))))

(defun %tap-bail-out (reason)
  "builtin::tap_bail_out(REASON): `Bail out!' at the outermost indentation; no
   stream says anything after it."
  (let* ((why (test-display-value reason))
         (root *tap-hub*))
    (loop do (setf (tap-hub-bailed root) t)
          while (tap-hub-parent root)
          do (setf root (tap-hub-parent root)))
    (let ((*tap-hub* root))
      (%tap-out "Bail out!~@[  ~A~]~%" (and why (plusp (length why)) why)))
    1))

(defun %tap-caller (level)
  "builtin::tap_caller(LEVEL): (PACKAGE, FILE, LINE, SUB) of perl's caller at LEVEL
   from the Perl method running now -- the place a row, a carp or a croak names."
  (let ((*tap-frame* (%tap-frame-at level)))
    (multiple-value-bind (file line) (%tap-caller-location)
      (vector (if (plusp *tap-frame*) (%p-frame-slot *tap-frame* 0) "main")
              file (or line 0)
              (if (plusp *tap-frame*) (%p-frame-sub-name *tap-frame*) (p-undef))))))

;;; ->output / ->failure_output / ->todo_output (#6140): the three streams
;;; %tap-stream-for reads.  A SETTER is Test::Builder::_new_fh: a filehandle
;;; (a glob, a glob reference, an IO object, a lexical or tied handle) is kept
;;; as it is; a SCALAR reference is opened for appending in memory; anything
;;; else is a file NAME opened for writing and autoflushed; an open that fails
;;; dies as perl's croak does.  The GETTER answers what was set, else the
;;; layer's own stream in a handle -- so `binmode($builder->failure_output,
;;; ':utf8')' re-layers the stream the diagnostics really go to (in place,
;;; #2777).  Under PCL_TAP_DIAG=stdout (the runners' single stream) a setter is
;;; ignored and a getter answers the handle NAME, as before #6140: real
;;; Test::Builder's defaults, STDOUT / STDERR / STDOUT.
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

(defun %tap-hub-handle (h index &optional (fh nil fh-p))
  "builtin::tap_hub_handle(HUB, INDEX [, FH]): INDEX 0 output, 1 failure_output,
   2 todo_output."
  (let* ((*tap-hub* (%tap-find-hub h)) (index (truncate (to-number index))))
    (cond
      ((eq (%tap-diag-mode) :stdout)
       (make-p-box (if (= index 1) "STDERR" "STDOUT")))
      (t
       (when (and fh-p (%pcl-definedp fh))
         (setf (svref *tap-handles* index) (%tap-new-fh fh)))
       (or (svref *tap-handles* index)
           (let ((own (if (= index 1) *tap-err-stream* *tap-stream*)))
             (make-p-box (or own (if (= index 1) "STDERR" "STDOUT")))))))))

(defun %tap-reset-handles (h)
  "builtin::tap_reset_handles(HUB): ->reset_outputs."
  (let ((*tap-hub* (%tap-find-hub h)))
    (fill *tap-handles* nil)
    1))

(defun %tap-builder-load ()
  "builtin::tap_builder_load(): lib/Test/Builder.pm has loaded -- this run is a
   Test::Builder program's.  Answers true when the run writes the runners' single
   stream (PCL_TAP_DIAG=stdout), whose got / expected text the baselines hold."
  (setf *tap-builder* t)
  (unless *test-original-pid*
    (setf *test-original-pid* (sb-posix:getpid)))
  (%tap-open-stream)
  (if (eq (%tap-diag-mode) :stdout) 1 0))

(defun %tap-load-module (package verb module imports version)
  "builtin::tap_load_module(PACKAGE, VERB, MODULE, IMPORTS, VERSION): `require
   MODULE' or `use MODULE VERSION LIST' as code of PACKAGE runs it.  IMPORTS is
   a reference to the list, undef for none written; VERSION may be undef."
  (let ((*pcl-current-package* (to-string package))
        (name (to-string module)) (verb (to-string verb)))
    (cond
      ((string= verb "use")
       (%test-load-module name
                          :import-args (if (%pcl-definedp imports) (p-cast-@ imports) :default)
                          :version (and (%pcl-definedp version) (to-string version))))
      ((string= verb "require") (%test-load-module name :do-import nil))
      (t (error "PCL internal: tap_load_module: verb ~S" verb)))
    1))

;;; ─── THE TWO FAMILIES AS PERL SEES THEM ────────────────────────────────────
;;; The mechanism of every other shim over a Lisp primitive (the BUILTIN package,
;;; as lib/Scalar/Util.pm and lib/List/Util.pm use it); nothing here is exported.
(eval-when (:load-toplevel :execute)
  (flet ((def (name fn &optional proto)
           (let ((sym (intern (%pcl-cl-sub-name name) "BUILTIN")))
             (when proto (%p-register-prototype fn proto))
             (setf (symbol-function sym) fn
                   (gethash sym *p-declared-subs*) :defined))))
    ;; perl's t/test.pl: bound into `main' by perl-tests/t/test.pl,
    ;; with the prototypes that file declares
    (def "tap_plan" #'%tpl-plan)
    (def "tap_done_testing" #'%tpl-done_testing)
    (def "tap_ok" #'%tpl-ok "$@")
    (def "tap_is" #'%tpl-is "$$@")
    (def "tap_isnt" #'%tpl-isnt "$$@")
    (def "tap_like" #'%tpl-like "$$@")
    (def "tap_unlike" #'%tpl-unlike "$$@")
    (def "tap_cmp_ok" #'%tpl-cmp_ok "$$$@")
    (def "tap_pass" #'%tpl-pass)
    (def "tap_fail" #'%tpl-fail)
    (def "tap_skip" #'%tpl-skip)
    (def "tap_skip_all" #'%tpl-skip_all)
    (def "tap_diag" #'%tpl-diag)
    (def "tap_note" #'%tpl-note)
    (def "tap_BAIL_OUT" #'%tpl-BAIL_OUT)
    (def "tap_curr_test" #'%tpl-curr_test)
    (def "tap_use_ok" #'%tpl-use_ok "$")
    (def "tap_require_ok" #'%tpl-require_ok "$")
    (def "tap_can_ok" #'%tpl-can_ok "$@")
    (def "tap__diag" #'%tpl-diag)
    (def "tap__qq" #'%tpl-_qq)
    (def "tap_next_test" #'%tpl-next_test)
    (def "tap_which_perl" #'%tpl-which_perl)
    (def "tap_skip_without_dynamic_extension" #'%tpl-skip_without_dynamic_extension)
    ;; lib/Test/Builder.pm and lib/Test/More.pm
    (def "tap_builder_load" #'%tap-builder-load)
    (def "tap_new_hub" #'%tap-new-hub)
    (def "tap_hub_child" #'%tap-hub-child)
    (def "tap_hub_parent" #'%tap-hub-parent-handle)
    (def "tap_set_hub" #'%tap-set-hub)
    (def "tap_hub_ok" #'%tap-hub-ok)
    (def "tap_hub_comment" #'%tap-hub-comment)
    (def "tap_hub_skip" #'%tap-hub-skip)
    (def "tap_hub_plan" #'%tap-hub-plan)
    (def "tap_hub_state" #'%tap-hub-state)
    (def "tap_hub_todo" #'%tap-hub-todo)
    (def "tap_hub_todo_push" #'%tap-hub-todo-push)
    (def "tap_hub_details" #'%tap-hub-details)
    (def "tap_hub_handle" #'%tap-hub-handle)
    (def "tap_reset_handles" #'%tap-reset-handles)
    (def "tap_bail_out" #'%tap-bail-out)
    (def "tap_caller" #'%tap-caller)
    (def "tap_deep" #'%tap-deep)
    (def "tap_explain" #'%tap-explain)
    (def "tap_load_module" #'%tap-load-module)))

;;; The harness preloads this file by name (--load, or %p-load-extension-file);
;;; lib/Test/Builder.pm and the t/test.pl stub ask for it through
;;; builtin::load_extension.  Whoever came first, it is loaded once.
(setf (gethash "pcl-test" *pcl-loaded-extensions*) t)
