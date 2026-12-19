;;; pcl: pipeline=v2 gen=v2-21200
;;;; Copyright (c) 2025-2026 the PCL authors
;;;; This is free software; you can redistribute it and/or modify it under the
;;;; same terms as the Perl 5 programming language system itself.
;;;; SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

(in-package :pcl)
(p-defpackage :main)
(in-package :main)
(pcl::p-eval-always (pcl::p-detect-table "lib/mro.pm"
 '(("maybe::next" "defined" 180 "builtin")
   ("maybe::next" "defined" 188 "builtin")
   ("maybe::next" "goto" 188 "builtin")
   ("mro" "_c3_linearize" 123 "list-call")
   ("mro" "_c3_linearize" 162 "list-call")
   ("mro" "_c3_linearize" 38 "list-call")
   ("mro" "_c3_linearize" 64 "list-call")
   ("mro" "_c3_linearize" 88 "list-call")
   ("mro" "_c3_linearize" 90 "list-call")
   ("mro" "_nextcan" 176 "list-call")
   ("mro" "_nextcan" 179 "list-call")
   ("mro" "_nextcan" 180 "list-call")
   ("mro" "_nextcan" 187 "list-call")
   ("mro" "_nextcan" 27 "list-call")
   ("mro" "caller" 123 "builtin")
   ("mro" "caller" 148 "builtin")
   ("mro" "caller" 149 "builtin")
   ("mro" "defined" 112 "builtin")
   ("mro" "defined" 123 "builtin")
   ("mro" "defined" 148 "builtin")
   ("mro" "defined" 153 "builtin")
   ("mro" "defined" 167 "builtin")
   ("mro" "defined" 64 "builtin")
   ("mro" "die" 112 "builtin")
   ("mro" "die" 123 "builtin")
   ("mro" "die" 148 "builtin")
   ("mro" "die" 150 "builtin")
   ("mro" "die" 158 "builtin")
   ("mro" "die" 169 "builtin")
   ("mro" "die" 64 "builtin")
   ("mro" "die" 76 "builtin")
   ("mro" "grep" 64 "builtin")
   ("mro" "grep" 95 "builtin")
   ("mro" "if" 123 "builtin")
   ("mro" "if" 148 "builtin")
   ("mro" "if" 64 "builtin")
   ("mro" "last" 105 "builtin")
   ("mro" "last" 107 "builtin")
   ("mro" "last" 109 "builtin")
   ("mro" "last" 155 "builtin")
   ("mro" "last" 96 "builtin")
   ("mro" "map" 64 "builtin")
   ("mro" "map" 90 "builtin")
   ("mro" "next" 153 "builtin")
   ("mro" "next" 154 "builtin")
   ("mro" "push" 115 "builtin")
   ("mro" "push" 64 "builtin")
   ("mro" "push" 91 "builtin")
   ("mro" "ref" 123 "builtin")
   ("mro" "ref" 146 "builtin")
   ("mro" "rindex" 123 "builtin")
   ("mro" "rindex" 157 "builtin")
   ("mro" "scalar" 64 "builtin")
   ("mro" "scalar" 95 "builtin")
   ("mro" "shift" 119 "builtin")
   ("mro" "shift" 64 "builtin")
   ("mro" "substr" 123 "builtin")
   ("mro" "substr" 148 "builtin")
   ("mro" "substr" 154 "builtin")
   ("mro" "substr" 160 "builtin")
   ("mro" "substr" 161 "builtin")
   ("mro" "undef" 123 "builtin")
   ("mro" "undef" 147 "builtin")
   ("mro" "unless" 64 "builtin")
   ("next" "goto" 180 "builtin"))
 '(("mro" "import" nil 30)
   ("mro" "unimport" nil 31)
   ("mro" "get_linear_isa" nil 36)
   ("mro" "get_mro" nil 44)
   ("mro" "set_mro" nil 45)
   ("mro" "get_isarev" nil 50)
   ("mro" "is_universal" nil 52)
   ("mro" "invalidate_all_method_caches" nil 63)
   ("mro" "method_changed_in" nil 64)
   ("mro" "_c3_linearize" nil 68)
   ("mro" "_nextcan" nil 144)
   ("next" "can" nil 176)
   ("next" "method" nil 178)
   ("maybe::next" "method" nil 186))))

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
(p-declare-sub pl-unimport :body)
(p-declare-sub pl-get_linear_isa :body)
(p-declare-sub pl-get_mro :body)
(p-declare-sub pl-set_mro :body)
(p-declare-sub pl-get_isarev :body)
(p-declare-sub pl-is_universal :body)
(p-declare-sub pl-invalidate_all_method_caches :body)
(p-declare-sub pl-method_changed_in :body)
(p-declare-sub pl-_c3_linearize :body)
(p-declare-sub pl-_nextcan :body)
(defvar $a (make-p-box nil))
(defvar $b (make-p-box nil))

;; Forward declarations for undeclared package globals
(p-defcell $c (make-p-box nil) :lexical t)
(p-defcell $cand (make-p-box nil) :lexical t)
(p-defcell $class (make-p-box nil) :lexical t)
(p-defcell $found (make-p-box nil) :lexical t)
(p-defcell $fq (make-p-box nil) :lexical t)
(p-defcell $head (make-p-box nil) :lexical t)
(p-defcell $i (make-p-box nil) :lexical t)
(p-defcell $in_tail (make-p-box nil) :lexical t)
(p-defcell $name (make-p-box nil) :lexical t)
(p-defcell $s (make-p-box nil) :lexical t)
(p-defcell $seen (make-p-box nil) :lexical t)
(p-defcell $self (make-p-box nil) :lexical t)
(p-defcell $sep (make-p-box nil) :lexical t)
(p-defcell $seq (make-p-box nil) :lexical t)
(p-defcell $stash (make-p-box nil) :lexical t)
(p-defcell $sub (make-p-box nil) :lexical t)
(p-defcell $throw_nomethod (make-p-box nil) :lexical t)
(p-defcell $type (make-p-box nil) :lexical t)
(p-defcell $u (make-p-box nil) :lexical t)
(p-defcell @c (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell @linear (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell @parents (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell @result (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell @seqs (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell mro::$VERSION (make-p-box nil))

(p-defcell $VERSION (make-p-box nil))

(p-eval-always (p-note-inc "strict"))

(p-eval-always (p-note-inc "warnings"))

(p-sub pl-import
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/mro.pm") (p-return-empty))))

(p-sub pl-unimport
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/mro.pm") (p-return-empty))))

(p-sub pl-get_linear_isa
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-raw-params (($class :scalar) ($type :scalar))
    (block nil (p-file "lib/mro.pm") (p-line 38) (p-tail-value (mro::pl-_c3_linearize $class)))))

(p-sub pl-get_mro
  (&rest %_args)
  (:returns :str :wantarray-insensitive t :writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/mro.pm") (p-line 44) (p-tail-value "c3"))))

(p-sub pl-set_mro
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/mro.pm") (p-line 45) (p-return-empty))))

(p-sub pl-get_isarev
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-line 50)
      (p-tail-value (make-p-box (make-array 0 :adjustable t :fill-pointer 0))))))

(p-eval-always (p-note-inc "strict"))

(p-sub pl-is_universal
  (&rest %_args)
  (:returns :num :wantarray-insensitive t :writes-args nil :needs (:nonlocal_exit.return))
  (p-raw-params (($class :scalar))
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 54)
        (p-if (p-str-eq $class "UNIVERSAL") (p-return 1))
        (p-line 55)
        (p-line 56)
        (p-foreach-raw ($u (p-cast-@ "UNIVERSAL::ISA" (p-symref-site)))
          :my
          t
          (p-line 57)
          (p-if (p-str-eq $u $class) (p-return 1)))
        (p-line 59)
        (p-caller-ctx (p-tail-value 0))))))

(p-sub pl-invalidate_all_method_caches
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/mro.pm") (p-line 63) (p-return-empty))))

(p-sub pl-method_changed_in
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/mro.pm") (p-line 64) (p-return-empty))))

(p-eval-always (p-note-inc "strict"))

(p-sub pl-_c3_linearize
  (&rest %_args)
  (:writes-args nil
    :needs (:nonlocal_exit.die :nonlocal_exit.loop_control :nonlocal_exit.return))
  (p-args-body
    (block nil
      (p-let (($class :box (make-p-box nil)) ($seen :box (make-p-box nil)))
        (p-scalar-ctx (p-list-= (vector $class $seen) @_))
        (p-file "lib/mro.pm")
        (p-void-ctx (p-line 70)
          (p-line 74)
          (p-my-= $seen
            (make-p-box (p-hash (p-cast-% (p-|| $seen (make-p-box (p-hash))) :rvalue))))
          (p-line 75)
          (p-if (p-post++ (p-gethash-deref-box $seen $class))
            (progn (p-line 76)
              (p-die :loc
                "lib/mro.pm line 76"
                (p-string-concat "Recursive inheritance detected in package '"
                  $class
                  (p-esc "'\\n")))))
          (p-line 79)
          (p-let ((@parents :array (make-array 0 :adjustable t :fill-pointer 0)))
            (p-array-= @parents (p-cast-@ (p-string-concat $class "::ISA") :rvalue))
            (p-line 82)
            (p-if (p-! @parents) (p-return (make-p-box (p-array-init $class))))
            (p-line 88)
            (p-if (p-== @parents 1)
              (p-return
                (make-p-box
                  (p-array-init $class
                    (p-cast-@
                      (p-scalar-ctx (mro::pl-_c3_linearize (p-aref-argbox @parents 0) $seen))
                      :rvalue)))))
            (p-line 90)
            (p-let ((@seqs :array (make-array 0 :adjustable t :fill-pointer 0)))
              (p-array-= @seqs
                (p-map
                  (lambda ($_)
                    (p-line 90)
                    (make-p-box
                      (p-array-init
                        (p-cast-@ (p-scalar-ctx (mro::pl-_c3_linearize $_ $seen)) :rvalue))))
                  @parents))
              (p-line 91)
              (p-push @seqs (make-p-box (p-array-init @parents)))
              (p-line 93)
              (p-let ((@result :array (make-array 0 :adjustable t :fill-pointer 0)))
                (p-array-= @result (vector $class))
                (p-line 94)
                (p-while 1
                  (p-line 95)
                  (p-array-= @seqs
                    (p-grep (lambda ($_) (p-line 95) (p-scalar (p-cast-@ $_ :rvalue))) @seqs))
                  (p-line 96)
                  (p-if (p-! @seqs) (p-last))
                  (p-line 99)
                  (p-let (($cand :box (make-p-box nil)))
                    (p-line 100)
                    (p-foreach ($seq @seqs)
                      :my
                      t
                      (p-line 101)
                      (p-let (($head :box (make-p-box nil)))
                        (p-my-= $head (p-aref-deref $seq 0))
                        (p-line 102)
                        (p-let (($in_tail :scalar 0))
                          (p-line 103)
                          (p-foreach ($s @seqs)
                            :my
                            t
                            (p-line 104)
                            (p-foreach-range-raw ($i 1 (p-array-last-index $s))
                              :my
                              t
                              (p-line 105)
                              (p-if (p-str-eq (p-aref-deref $s $i) $head)
                                (progn (p-line 105) (setf $in_tail 1) (p-line 105) (p-last))))
                            (p-line 107)
                            (p-if $in_tail (p-last)))
                          (p-line 109)
                          (p-if (p-! $in_tail)
                            (progn (p-line 109) (p-my-= $cand $head) (p-line 109) (p-last))))))
                    (p-line 112)
                    (p-if (p-! (p-defined $cand))
                      (p-die :loc
                        "lib/mro.pm line 112"
                        (p-string-concat "Inconsistent hierarchy during C3 merge of '"
                          $class
                          (p-esc "'\\n"))))
                    (p-line 115)
                    (p-push @result $cand)
                    (p-line 118)
                    (p-foreach ($seq @seqs)
                      :my
                      t
                      (p-line 119)
                      (p-if
                        (p-&& (p-cast-@ $seq :rvalue) (p-str-eq (p-aref-deref $seq 0) $cand))
                        (p-shift (p-cast-@ $seq))))))
                (p-line 123)
                (p-caller-ctx (p-tail-value (p-backslash @result)))))))))))

(p-eval-always (p-note-inc "strict"))

(p-sub pl-_nextcan
  (&rest %_args)
  (:writes-args t
    :needs (:nonlocal_exit.die :nonlocal_exit.loop_control :nonlocal_exit.return))
  (p-raw-params (($self :scalar) ($throw_nomethod :scalar))
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 146)
        (p-let (($class :box (make-p-box nil)))
          (p-my-= $class (p-|| (p-ref $self) $self))
          (p-line 147)
          (p-let (($fq :str (%pcl-to-string-strict (p-undef) "$fq")))
            (p-line 147)
            (p-let (($found :box (make-p-box nil)))
              (p-my-= $found 0)
              (p-line 148)
              (p-let (($i :scalar 1))
                (p-for ()
                  (t)
                  ((p-incf-raw $i :numeric))
                  (p-line 149)
                  (p-let ((@c :array (make-array 0 :adjustable t :fill-pointer 0)))
                    (p-array-= @c (p-list-ctx (p-caller $i)))
                    (p-line 150)
                    (p-if (p-! @c)
                      (p-die :loc
                        "lib/mro.pm line 150"
                        "next::method/next::can/maybe::next::method must be used in method context"))
                    (p-line 152)
                    (p-let (($sub :box (make-p-box nil)))
                      (p-my-= $sub (p-aref @c 3))
                      (p-line 153)
                      (p-if
                        (p-|| (p-|| (p-! (p-defined $sub)) (p-str-eq $sub "(eval)"))
                          (p-str-eq $sub "DB::sub"))
                        (p-next))
                      (p-line 154)
                      (p-if (p-str-eq (p-substr $sub -10) "::__ANON__") (p-next))
                      (p-line 155)
                      (p-if (p-== (p-pre++ $found) 2)
                        (progn (p-line 155)
                          (setf $fq (%pcl-to-string-strict $sub "$fq"))
                          (p-line 155)
                          (p-last)))))))
              (p-line 157)
              (p-let (($sep :num (%pcl-to-number-strict (p-rindex $fq "::") "$sep")))
                (p-line 158)
                (p-if (p-< $sep 0)
                  (p-die :loc
                    "lib/mro.pm line 158"
                    "next::method/next::can/maybe::next::method cannot find enclosing method"))
                (p-line 160)
                (p-let (($stash :str (%pcl-to-string-strict (p-substr $fq 0 $sep) "$stash")))
                  (p-line 161)
                  (p-let (($name :box (make-p-box nil)))
                    (p-my-= $name (p-substr $fq (p-+ $sep 2)))
                    (p-line 162)
                    (p-let ((@linear :array (make-array 0 :adjustable t :fill-pointer 0)))
                      (p-array-= @linear
                        (p-cast-@ (p-scalar-ctx (mro::pl-_c3_linearize $class)) :strict))
                      (p-line 163)
                      (p-let (($i :box (make-p-box nil)))
                        (p-my-= $i 0)
                        (p-line 164)
                        (p-while (p-&& (p-< $i @linear) (p-str-ne (p-aref @linear $i) $stash))
                          (p-line 164)
                          (p-post++ $i))
                        (p-line 165)
                        (p-line 166)
                        (p-foreach
                          ($c
                            (p-aslice @linear (p-.. (p-+ $i 1) (p-array-last-index @linear))))
                          :dyn
                          t
                          :my
                          t
                          (p-line 167)
                          (p-if (p-coderef-defined-p (p-string-concat $c "::" $name))
                            (p-return (p-backslash-sub-ref (p-string-concat $c "::" $name)))))
                        (p-line 169)
                        (p-if $throw_nomethod
                          (p-die :loc
                            "lib/mro.pm line 169"
                            (p-string-concat "No next::method '" $name "' found for " $class)))
                        (p-line 170)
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
    (block nil (p-file "lib/mro.pm") (p-line 176) (mro::pl-_nextcan (p-aref-argbox @_ 0) 0))))

(p-sub pl-method
  (&rest %_args)
  (:writes-args t :needs (:nonlocal_exit.goto))
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 179)
        (p-let (($method :box (make-p-box nil)))
          (p-my-= $method (p-scalar-ctx (mro::pl-_nextcan (p-aref-argbox @_ 0) 1)))
          (p-line 180)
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
      (p-void-ctx (p-line 187)
        (p-let (($method :box (make-p-box nil)))
          (p-my-= $method (p-scalar-ctx (mro::pl-_nextcan (p-aref-argbox @_ 0) 0)))
          (p-line 188)
          (p-if (p-defined $method) (p-goto-sub (p-get-coderef $method)))
          (p-line 189)
          (p-caller-ctx (p-return-empty)))))))

(pcl::p-eval-always (pcl::p-detect-end "lib/mro.pm"))
(p-run-compile-phase-blocks)

(in-package :mro)

(p-set-current-package :mro "mro")

(p-file "lib/mro.pm")

(p-line 24)

(p-line 25)

(p-line 27)

(p-scalar-= mro::$VERSION "1.29")

(in-package :next)

(p-set-current-package :next "next")

(in-package :|maybe::next|)

(p-set-current-package :|maybe::next| "maybe::next")

(p-file "lib/mro.pm")

(p-line 192)

(p-unit-value
1
)

