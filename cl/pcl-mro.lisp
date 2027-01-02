;;; pcl: pipeline=v2 gen=v2-26800
;;;; Copyright (c) 2025-2026 the PCL authors
;;;; This is free software; you can redistribute it and/or modify it under the
;;;; same terms as the Perl 5 programming language system itself.
;;;; SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

(in-package :pcl)
(p-defpackage :main)
(in-package :main)
(pcl::p-eval-always (pcl::p-detect-table "lib/mro.pm"
 '(("builtin" "class_mro" 31 "unknown")
   ("builtin" "class_mro" 32 "unknown")
   ("builtin" "class_mro" 33 "unknown")
   ("builtin" "linear_isa" 27 "unknown")
   ("builtin" "linear_isa" 31 "unknown")
   ("builtin" "linear_isa" 76 "unknown")
   ("builtin" "linear_isa" 96 "unknown")
   ("maybe::next" "defined" 114 "builtin")
   ("maybe::next" "defined" 122 "builtin")
   ("maybe::next" "goto" 122 "builtin")
   ("mro" "_croak_at_wrapper" 103 "list-call")
   ("mro" "_croak_at_wrapper" 76 "list-call")
   ("mro" "_croak_at_wrapper" 82 "list-call")
   ("mro" "_croak_at_wrapper" 84 "list-call")
   ("mro" "_croak_at_wrapper" 92 "list-call")
   ("mro" "_nextcan" 110 "list-call")
   ("mro" "_nextcan" 113 "list-call")
   ("mro" "_nextcan" 114 "list-call")
   ("mro" "_nextcan" 121 "list-call")
   ("mro" "_nextcan" 25 "list-call")
   ("mro" "caller" 27 "builtin")
   ("mro" "caller" 52 "builtin")
   ("mro" "caller" 75 "builtin")
   ("mro" "caller" 76 "builtin")
   ("mro" "caller" 82 "builtin")
   ("mro" "caller" 83 "builtin")
   ("mro" "defined" 101 "builtin")
   ("mro" "defined" 76 "builtin")
   ("mro" "defined" 82 "builtin")
   ("mro" "defined" 87 "builtin")
   ("mro" "die" 52 "builtin")
   ("mro" "die" 76 "builtin")
   ("mro" "if" 76 "builtin")
   ("mro" "if" 82 "builtin")
   ("mro" "last" 89 "builtin")
   ("mro" "next" 87 "builtin")
   ("mro" "next" 88 "builtin")
   ("mro" "ref" 76 "builtin")
   ("mro" "ref" 80 "builtin")
   ("mro" "rindex" 76 "builtin")
   ("mro" "rindex" 91 "builtin")
   ("mro" "scalar" 27 "builtin")
   ("mro" "set_mro" 27 "list-call")
   ("mro" "substr" 76 "builtin")
   ("mro" "substr" 82 "builtin")
   ("mro" "substr" 88 "builtin")
   ("mro" "substr" 94 "builtin")
   ("mro" "substr" 95 "builtin")
   ("mro" "undef" 76 "builtin")
   ("mro" "undef" 81 "builtin")
   ("next" "goto" 114 "builtin"))
 '(("mro" "import" nil 27)
   ("mro" "get_linear_isa" nil 31)
   ("mro" "get_mro" nil 32)
   ("mro" "set_mro" nil 33)
   ("mro" "get_isarev" nil 38)
   ("mro" "is_universal" nil 40)
   ("mro" "invalidate_all_method_caches" nil 51)
   ("mro" "method_changed_in" nil 52)
   ("mro" "_croak_at_wrapper" nil 74)
   ("mro" "_nextcan" nil 78)
   ("next" "can" nil 110)
   ("next" "method" nil 112)
   ("maybe::next" "method" nil 120))))

(pcl:p-defpackage :builtin)
(pcl:p-defpackage :|maybe::next|)
(pcl:p-defpackage :mro)
(pcl:p-defpackage :next)

(pcl:p-declare-sub next::pl-method)
(pcl:p-declare-sub |maybe::next|::pl-method)

(defvar $a (make-p-box nil))
(defvar $b (make-p-box nil))



;;; package mro
(p-defpackage :mro)
(in-package :mro)
(p-defclass plc-mro () ())
(p-register-pkg-name :mro "mro")

(p-declare-sub pl-import :body)
(p-declare-sub pl-get_linear_isa :body)
(p-declare-sub pl-get_mro :body)
(p-declare-sub pl-set_mro :body)
(p-declare-sub pl-get_isarev :body)
(p-declare-sub pl-is_universal :body)
(p-declare-sub pl-invalidate_all_method_caches :body)
(p-declare-sub pl-method_changed_in :body)
(p-declare-sub pl-_croak_at_wrapper :body)
(p-declare-sub pl-_nextcan :body)
(defvar $a (make-p-box nil))
(defvar $b (make-p-box nil))

;; Forward declarations for undeclared package globals
(p-defcell $c (make-p-box nil) :lexical t)
(p-defcell $class (make-p-box nil) :lexical t)
(p-defcell $found (make-p-box nil) :lexical t)
(p-defcell $fq (make-p-box nil) :lexical t)
(p-defcell $i (make-p-box nil) :lexical t)
(p-defcell $name (make-p-box nil) :lexical t)
(p-defcell $self (make-p-box nil) :lexical t)
(p-defcell $sep (make-p-box nil) :lexical t)
(p-defcell $stash (make-p-box nil) :lexical t)
(p-defcell $sub (make-p-box nil) :lexical t)
(p-defcell $throw_nomethod (make-p-box nil) :lexical t)
(p-defcell $u (make-p-box nil) :lexical t)
(p-defcell @at (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell @c (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell @linear (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell mro::$VERSION (make-p-box nil))

(p-defcell $VERSION (make-p-box nil))

(p-eval-always (p-note-inc "strict"))

(p-eval-always (p-note-inc "warnings"))

(p-sub pl-import
  (&rest %_args)
  (:writes-args t :needs ())
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-line 27)
      (let ((--pcl-if-ret--0 nil))
        (p-if (setf --pcl-if-ret--0 (p-aref @_ 1))
          (setf --pcl-if-ret--0
            (mro::pl-set_mro (p-scalar (p-scalar-ctx (p-caller))) (p-aref-argbox @_ 1)))
          nil)
        --pcl-if-ret--0))))

(p-sub pl-get_linear_isa
  (&rest %_args)
  (:writes-args t :needs ())
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-line 31)
      (p-tail-value
        (make-p-box
          (p-array-init
            (p-list-ctx (builtin::pl-linear_isa (p-aref-argbox @_ 0) (p-aref-argbox @_ 1)))))))))

(p-sub pl-get_mro
  (&rest %_args)
  (:writes-args t :needs ())
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-line 32)
      (p-tail-value (builtin::pl-class_mro (p-aref-argbox @_ 0))))))

(p-sub pl-set_mro
  (&rest %_args)
  (:writes-args t :needs ())
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 33)
        (builtin::pl-class_mro (p-aref-argbox @_ 0) (p-aref-argbox @_ 1))
        (p-line 33)
        (p-caller-ctx (p-return-empty))))))

(p-sub pl-get_isarev
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-line 38)
      (p-tail-value (make-p-box (make-array 0 :adjustable t :fill-pointer 0))))))

(p-eval-always (p-note-inc "strict"))

(p-sub pl-is_universal
  (&rest %_args)
  (:returns :num :wantarray-insensitive t :writes-args nil :needs (:nonlocal_exit.return))
  (p-raw-params (($class :scalar))
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 42)
        (p-if (p-str-eq $class "UNIVERSAL") (p-return 1))
        (p-line 43)
        (p-line 44)
        (p-foreach-raw ($u (p-cast-@ "UNIVERSAL::ISA" (p-symref-site)))
          :my
          t
          (p-line 45)
          (p-if (p-str-eq $u $class) (p-return 1)))
        (p-line 47)
        (p-caller-ctx (p-tail-value 0))))))

(p-sub pl-invalidate_all_method_caches
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/mro.pm") (p-line 51) (p-return-empty))))

(p-sub pl-method_changed_in
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/mro.pm") (p-line 52) (p-return-empty))))

(p-sub pl-_croak_at_wrapper
  (&rest %_args)
  (:writes-args nil :needs (:nonlocal_exit.die))
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 75)
        (p-let ((@at :array (make-array 0 :adjustable t :fill-pointer 0)))
          (p-array-= @at (p-aref-deref (p-list-ctx (p-caller 1)) (vector 1 2)))
          (p-line 76)
          (p-caller-ctx
            (p-die :loc
              "lib/mro.pm line 76"
              (p-string-concat (p-aref @_ 0)
                " at "
                (p-aref @at 0)
                " line "
                (p-aref @at 1)
                (p-esc ".\\n")))))))))

(p-eval-always (p-note-inc "strict"))

(p-sub pl-_nextcan
  (&rest %_args)
  (:writes-args nil :needs (:nonlocal_exit.loop_control :nonlocal_exit.return))
  (p-raw-params (($self :scalar) ($throw_nomethod :scalar))
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 80)
        (p-let (($class :box (make-p-box nil)))
          (p-my-= $class (p-|| (p-ref $self) $self))
          (p-line 81)
          (p-let (($fq :str (%pcl-to-string-strict (p-undef) "$fq")))
            (p-line 81)
            (p-let (($found :box (make-p-box nil)))
              (p-my-= $found 0)
              (p-line 82)
              (p-let (($i :scalar 1))
                (p-for ()
                  (t)
                  ((p-incf-raw $i :numeric))
                  (p-line 83)
                  (p-let ((@c :array (make-array 0 :adjustable t :fill-pointer 0)))
                    (p-array-= @c (p-list-ctx (p-caller $i)))
                    (p-line 84)
                    (p-if (p-! @c)
                      (mro::pl-_croak_at_wrapper
                        "next::method/next::can/maybe::next::method must be used in method context"))
                    (p-line 86)
                    (p-let (($sub :box (make-p-box nil)))
                      (p-my-= $sub (p-aref @c 3))
                      (p-line 87)
                      (p-if
                        (p-|| (p-|| (p-! (p-defined $sub)) (p-str-eq $sub "(eval)"))
                          (p-str-eq $sub "DB::sub"))
                        (p-next))
                      (p-line 88)
                      (p-if (p-str-eq (p-substr $sub -10) "::__ANON__") (p-next))
                      (p-line 89)
                      (p-if (p-== (p-pre++ $found) 2)
                        (progn (p-line 89)
                          (setf $fq (%pcl-to-string-strict $sub "$fq"))
                          (p-line 89)
                          (p-last)))))))
              (p-line 91)
              (p-let (($sep :num (%pcl-to-number-strict (p-rindex $fq "::") "$sep")))
                (p-line 92)
                (p-if (p-< $sep 0)
                  (mro::pl-_croak_at_wrapper
                    "next::method/next::can/maybe::next::method cannot find enclosing method"))
                (p-line 94)
                (p-let (($stash :str (%pcl-to-string-strict (p-substr $fq 0 $sep) "$stash")))
                  (p-line 95)
                  (p-let (($name :box (make-p-box nil)))
                    (p-my-= $name (p-substr $fq (p-+ $sep 2)))
                    (p-line 96)
                    (p-let ((@linear :array (make-array 0 :adjustable t :fill-pointer 0)))
                      (p-array-= @linear (p-list-ctx (builtin::pl-linear_isa $class "c3")))
                      (p-line 97)
                      (p-let (($i :box (make-p-box nil)))
                        (p-my-= $i 0)
                        (p-line 98)
                        (p-while (p-&& (p-< $i @linear) (p-str-ne (p-aref @linear $i) $stash))
                          (p-line 98)
                          (p-post++ $i))
                        (p-line 99)
                        (p-line 100)
                        (p-foreach
                          ($c
                            (p-viv-slice
                              (p-aslice @linear (p-.. (p-+ $i 1) (p-array-last-index @linear)))))
                          :dyn
                          t
                          :my
                          t
                          (p-line 101)
                          (p-if (p-coderef-defined-p (p-string-concat $c "::" $name))
                            (p-return (p-backslash-sub-ref (p-string-concat $c "::" $name)))))
                        (p-line 103)
                        (p-if $throw_nomethod
                          (mro::pl-_croak_at_wrapper
                            (p-string-concat "No next::method '" $name "' found for " $class)))
                        (p-line 104)
                        (p-caller-ctx (p-return-empty))))))))))))))

;;; package next
(p-defpackage :next)
(in-package :next)
(p-defclass plc-next () ())
(p-register-pkg-name :next "next")

(p-declare-sub pl-can :body)
(p-declare-sub pl-method :body)
(defvar $a (make-p-box nil))
(defvar $b (make-p-box nil))

;; Forward declarations for undeclared package globals
(p-defcell $method (make-p-box nil) :lexical t)


(p-sub pl-can
  (&rest %_args)
  (:writes-args t :needs ())
  (p-args-body
    (block nil (p-file "lib/mro.pm") (p-line 110) (mro::pl-_nextcan (p-aref-argbox @_ 0) 0))))

(p-sub pl-method
  (&rest %_args)
  (:writes-args t :needs (:nonlocal_exit.goto))
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 113)
        (p-let (($method :box (make-p-box nil)))
          (p-my-= $method (p-scalar-ctx (mro::pl-_nextcan (p-aref-argbox @_ 0) 1)))
          (p-line 114)
          (p-goto-sub (p-get-coderef $method)))))))

;;; package maybe::next
(p-defpackage :|maybe::next|)
(in-package :|maybe::next|)
(p-defclass plc-maybe-next () ())
(p-register-pkg-name :|maybe::next| "maybe::next")

(p-declare-sub pl-method :body)
(defvar $a (make-p-box nil))
(defvar $b (make-p-box nil))

;; Forward declarations for undeclared package globals
(p-defcell $method (make-p-box nil) :lexical t)


(p-sub pl-method
  (&rest %_args)
  (:writes-args t :needs (:nonlocal_exit.goto))
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 121)
        (p-let (($method :box (make-p-box nil)))
          (p-my-= $method (p-scalar-ctx (mro::pl-_nextcan (p-aref-argbox @_ 0) 0)))
          (p-line 122)
          (p-if (p-defined $method) (p-goto-sub (p-get-coderef $method)))
          (p-line 123)
          (p-caller-ctx (p-return-empty)))))))

(pcl::p-eval-always (pcl::p-detect-end "lib/mro.pm"))
(p-run-compile-phase-blocks)

(in-package :mro)

(p-set-current-package :mro "mro")

(p-file "lib/mro.pm")

(p-line 22)

(p-line 23)

(p-line 25)

(p-scalar-= mro::$VERSION "1.29")

(in-package :next)

(p-set-current-package :next "next")

(in-package :|maybe::next|)

(p-set-current-package :|maybe::next| "maybe::next")

(p-file "lib/mro.pm")

(p-line 126)

(p-unit-value
1
)

