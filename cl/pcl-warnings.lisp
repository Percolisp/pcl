;;; pcl: pipeline=v2 gen=v2-19100
;;;; Copyright (c) 2025-2026 the PCL authors
;;;; This is free software; you can redistribute it and/or modify it under the
;;;; same terms as the Perl 5 programming language system itself.
;;;; SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

(in-package :pcl)
(p-defpackage :main)
(in-package :main)
(pcl::p-eval-always (pcl::p-detect-table "lib/warnings.pm"
 '(("warnings" "defined" 31 "builtin")
   ("warnings" "defined" 56 "builtin")
   ("warnings" "if" 31 "builtin")
   ("warnings" "next" 56 "builtin")
   ("warnings" "pop" 63 "builtin")
   ("warnings" "pop" 68 "builtin")
   ("warnings" "pop" 69 "builtin")
   ("warnings" "pop" 74 "builtin")
   ("warnings" "values" 31 "builtin")
   ("warnings" "values" 58 "builtin")
   ("warnings" "warn" 63 "list-call")
   ("warnings" "warn" 69 "list-call")
   ("warnings" "warn" 75 "list-call"))
 '(("warnings" "import" nil 24)
   ("warnings" "unimport" nil 25)
   ("warnings" "enabled" nil 28)
   ("warnings" "fatal_enabled" nil 29)
   ("warnings" "enabled_at_level" nil 30)
   ("warnings" "fatal_enabled_at_level" nil 31)
   ("warnings" "register_categories" nil 54)
   ("warnings" "warn" nil 67)
   ("warnings" "warnif" nil 73))))

(pcl:p-defpackage :warnings)

(defvar $a (make-p-box nil))
(defvar $b (make-p-box nil))



;;; package warnings
(p-defpackage :warnings)
(in-package :warnings)
(p-defclass plc-warnings () ())
(p-register-pkg-name :warnings "warnings")

(p-declare-sub pl-import :body)
(p-declare-sub pl-unimport :body)
(p-declare-sub pl-enabled :body)
(p-declare-sub pl-fatal_enabled :body)
(p-declare-sub pl-enabled_at_level :body)
(p-declare-sub pl-fatal_enabled_at_level :body)
(p-declare-sub pl-register_categories :body)
(p-declare-sub pl-warn :body)
(p-declare-sub pl-warnif :body)
(defvar $a (make-p-box nil))
(defvar $b (make-p-box nil))

;; Forward declarations for undeclared package globals
(p-defcell $bit (make-p-box nil) :lexical t)
(p-defcell $message (make-p-box nil) :lexical t)
(p-defcell $name (make-p-box nil) :lexical t)
(p-defcell $off (make-p-box nil) :lexical t)
(p-defcell warnings::$VERSION (make-p-box nil))
(p-defcell warnings::%Offsets (make-hash-table :test 'equal))

(p-defcell $VERSION (make-p-box nil))

(p-eval-always (p-note-inc "strict"))

(p-sub pl-import
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/warnings.pm") (p-return-empty))))

(p-sub pl-unimport
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/warnings.pm") (p-return-empty))))

(p-sub pl-enabled
  (&rest %_args)
  (:returns :num :wantarray-insensitive t :writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/warnings.pm") (p-line 28) (p-tail-value 1))))

(p-sub pl-fatal_enabled
  (&rest %_args)
  (:returns :num :wantarray-insensitive t :writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/warnings.pm") (p-line 29) (p-tail-value 0))))

(p-sub pl-enabled_at_level
  (&rest %_args)
  (:returns :num :wantarray-insensitive t :writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/warnings.pm") (p-line 30) (p-tail-value 1))))

(p-sub pl-fatal_enabled_at_level
  (&rest %_args)
  (:returns :num :wantarray-insensitive t :writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/warnings.pm") (p-line 31) (p-tail-value 0))))

(p-sub pl-register_categories
  (&rest %_args)
  (:writes-args nil :needs (:nonlocal_exit.loop_control))
  (p-args-body
    (block nil
      (p-file "lib/warnings.pm")
      (p-void-ctx (p-line 55)
        (p-foreach-raw ($name @_)
          :my
          t
          (p-line 56)
          (p-if (p-defined (p-gethash warnings::%Offsets $name)) (p-next))
          (p-line 57)
          (p-let (($bit :box (make-p-box nil)))
            (p-my-= $bit 0)
            (p-line 58)
            (p-foreach-raw ($off (p-values warnings::%Offsets))
              :my
              t
              (p-line 59)
              (p-if (p-> $off $bit) (p-my-= $bit $off)))
            (p-line 61)
            (p-setf (p-gethash warnings::%Offsets $name) (p-+ $bit 2))))
        (p-line 63)
        (p-caller-ctx (p-return-empty))))))

(p-sub pl-warn
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body
    (block nil
      (p-file "lib/warnings.pm")
      (p-void-ctx (p-line 68)
        (p-let (($message :box (make-p-box nil)))
          (p-my-= $message (p-pop @_))
          (p-line 69)
          (p-caller-ctx (p-warn :loc "lib/warnings.pm line 69" $message)))))))

(p-sub pl-warnif
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body
    (block nil
      (p-file "lib/warnings.pm")
      (p-void-ctx (p-line 74)
        (p-let (($message :box (make-p-box nil)))
          (p-my-= $message (p-pop @_))
          (p-line 75)
          (p-caller-ctx (p-warn :loc "lib/warnings.pm line 75" $message)))))))

(pcl::p-eval-always (pcl::p-detect-end "lib/warnings.pm"))
(p-run-compile-phase-blocks)

(p-set-current-package :warnings "warnings")

(p-file "lib/warnings.pm")

(p-line 19)

(p-line 21)

(p-scalar-= warnings::$VERSION "1.70")

(p-line 78)

(p-unit-value
1
)

