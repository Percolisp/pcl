;;; pcl: pipeline=v2 gen=v2-23000
;;;; Copyright (c) 2025-2026 the PCL authors
;;;; This is free software; you can redistribute it and/or modify it under the
;;;; same terms as the Perl 5 programming language system itself.
;;;; SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

(in-package :pcl)
(p-defpackage :main)
(in-package :main)
(pcl::p-eval-always (pcl::p-detect-table "lib/mro.pm"
 '(("maybe::next" "defined" 209 "builtin")
   ("maybe::next" "defined" 217 "builtin")
   ("maybe::next" "goto" 217 "builtin")
   ("mro" "_c3_cached" 171 "list-call")
   ("mro" "_c3_cached" 191 "list-call")
   ("mro" "_c3_cached" 38 "list-call")
   ("mro" "_c3_isa_key" 53 "list-call")
   ("mro" "_c3_isa_key" 58 "list-call")
   ("mro" "_c3_isa_key" 60 "list-call")
   ("mro" "_c3_linearize" 111 "list-call")
   ("mro" "_c3_linearize" 113 "list-call")
   ("mro" "_c3_linearize" 53 "list-call")
   ("mro" "_c3_linearize" 59 "list-call")
   ("mro" "_c3_linearize" 87 "list-call")
   ("mro" "_croak_at_wrapper" 171 "list-call")
   ("mro" "_croak_at_wrapper" 177 "list-call")
   ("mro" "_croak_at_wrapper" 179 "list-call")
   ("mro" "_croak_at_wrapper" 187 "list-call")
   ("mro" "_croak_at_wrapper" 198 "list-call")
   ("mro" "_nextcan" 205 "list-call")
   ("mro" "_nextcan" 208 "list-call")
   ("mro" "_nextcan" 209 "list-call")
   ("mro" "_nextcan" 216 "list-call")
   ("mro" "_nextcan" 48 "list-call")
   ("mro" "caller" 146 "builtin")
   ("mro" "caller" 170 "builtin")
   ("mro" "caller" 171 "builtin")
   ("mro" "caller" 177 "builtin")
   ("mro" "caller" 178 "builtin")
   ("mro" "defined" 135 "builtin")
   ("mro" "defined" 171 "builtin")
   ("mro" "defined" 177 "builtin")
   ("mro" "defined" 182 "builtin")
   ("mro" "defined" 196 "builtin")
   ("mro" "defined" 87 "builtin")
   ("mro" "die" 135 "builtin")
   ("mro" "die" 146 "builtin")
   ("mro" "die" 171 "builtin")
   ("mro" "die" 87 "builtin")
   ("mro" "die" 99 "builtin")
   ("mro" "grep" 118 "builtin")
   ("mro" "grep" 87 "builtin")
   ("mro" "if" 171 "builtin")
   ("mro" "if" 177 "builtin")
   ("mro" "if" 87 "builtin")
   ("mro" "join" 38 "builtin")
   ("mro" "join" 52 "builtin")
   ("mro" "last" 119 "builtin")
   ("mro" "last" 128 "builtin")
   ("mro" "last" 130 "builtin")
   ("mro" "last" 132 "builtin")
   ("mro" "last" 184 "builtin")
   ("mro" "map" 113 "builtin")
   ("mro" "map" 87 "builtin")
   ("mro" "next" 182 "builtin")
   ("mro" "next" 183 "builtin")
   ("mro" "push" 114 "builtin")
   ("mro" "push" 138 "builtin")
   ("mro" "push" 87 "builtin")
   ("mro" "ref" 171 "builtin")
   ("mro" "ref" 175 "builtin")
   ("mro" "rindex" 171 "builtin")
   ("mro" "rindex" 186 "builtin")
   ("mro" "scalar" 118 "builtin")
   ("mro" "scalar" 87 "builtin")
   ("mro" "shift" 142 "builtin")
   ("mro" "shift" 87 "builtin")
   ("mro" "substr" 171 "builtin")
   ("mro" "substr" 177 "builtin")
   ("mro" "substr" 183 "builtin")
   ("mro" "substr" 189 "builtin")
   ("mro" "substr" 190 "builtin")
   ("mro" "undef" 171 "builtin")
   ("mro" "undef" 176 "builtin")
   ("mro" "unless" 87 "builtin")
   ("next" "goto" 209 "builtin"))
 '(("mro" "import" nil 30)
   ("mro" "unimport" nil 31)
   ("mro" "get_linear_isa" nil 36)
   ("mro" "_c3_isa_key" nil 49)
   ("mro" "_c3_cached" nil 55)
   ("mro" "get_mro" nil 67)
   ("mro" "set_mro" nil 68)
   ("mro" "get_isarev" nil 73)
   ("mro" "is_universal" nil 75)
   ("mro" "invalidate_all_method_caches" nil 86)
   ("mro" "method_changed_in" nil 87)
   ("mro" "_c3_linearize" nil 91)
   ("mro" "_croak_at_wrapper" nil 169)
   ("mro" "_nextcan" nil 173)
   ("next" "can" nil 205)
   ("next" "method" nil 207)
   ("maybe::next" "method" nil 215))))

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
(p-declare-sub pl-_c3_isa_key :body)
(p-declare-sub pl-_c3_cached :body)
(p-declare-sub pl-get_mro :body)
(p-declare-sub pl-set_mro :body)
(p-declare-sub pl-get_isarev :body)
(p-declare-sub pl-is_universal :body)
(p-declare-sub pl-invalidate_all_method_caches :body)
(p-declare-sub pl-method_changed_in :body)
(p-declare-sub pl-_c3_linearize :body)
(p-declare-sub pl-_croak_at_wrapper :body)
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
(p-defcell $kept (make-p-box nil) :lexical t)
(p-defcell $key (make-p-box nil) :lexical t)
(p-defcell $linear (make-p-box nil) :lexical t)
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
(p-defcell @at (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell @c (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell @parents (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell @result (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell @seqs (make-array 0 :adjustable t :fill-pointer 0) :lexical t)
(p-defcell mro::$VERSION (make-p-box nil))

(p-defcell $VERSION (make-p-box nil))
(p-defcell %C3_KEPT__file__3536017699316788000 (make-hash-table :test 'equal) :perl "%C3_KEPT" :why :captured)
(p-my-cell ((%C3_KEPT__file__3536017699316788000 (make-hash-table :test 'equal))))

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
    (block nil
      (p-file "lib/mro.pm")
      (p-line 38)
      (p-tail-value
        (make-p-box (p-array-init (p-cast-@ (p-scalar-ctx (mro::pl-_c3_cached $class)) :strict)))))))

(p-eval-always (p-note-inc "strict"))

(p-sub pl-_c3_isa_key
  (&rest %_args)
  (:wantarray-insensitive t :writes-args t :needs ())
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 50)
        (p-line 51)
        (p-let (($key :scalar ""))
          (p-line 52)
          (p-foreach-raw ($c (p-cast-@ (p-aref-box @_ 0)))
            :my
            t
            (p-line 52)
            (p-.=-raw $key
              (p-. (p-join (p-esc "\\u0000") (p-cast-@ (p-string-concat $c "::ISA") :rvalue))
                (p-esc "\\u0001"))))
          (p-line 53)
          (p-caller-ctx (p-tail-value $key)))))))

(p-sub pl-_c3_cached
  (&rest %_args)
  (:writes-args nil
    :captures (%C3_KEPT__file__3536017699316788000)
    :needs (:nonlocal_exit.return))
  (p-raw-params (($class :scalar))
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 57)
        (p-let (($kept :box (make-p-box nil)))
          (p-my-= $kept (p-gethash %C3_KEPT__file__3536017699316788000 $class))
          (p-line 58)
          (p-if
            (p-&& $kept
              (p-str-eq
                (p-insensitive-call nil
                  (mro::pl-_c3_isa_key (p-aref-deref-argbox $kept 0 :strict-lv)))
                (p-aref-deref $kept 1 :strict-lv)))
            (p-return (p-aref-deref $kept 0 :strict-lv)))
          (p-line 59)
          (p-let (($linear :box (make-p-box nil)))
            (p-my-= $linear (p-scalar-ctx (mro::pl-_c3_linearize $class)))
            (p-line 60)
            (p-setf (p-gethash %C3_KEPT__file__3536017699316788000 $class)
              (make-p-box
                (p-array-init $linear (p-insensitive-call t (mro::pl-_c3_isa_key $linear)))))
            (p-line 61)
            (p-caller-ctx (p-tail-value $linear))))))))

(p-sub pl-get_mro
  (&rest %_args)
  (:returns :str :wantarray-insensitive t :writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/mro.pm") (p-line 67) (p-tail-value "c3"))))

(p-sub pl-set_mro
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/mro.pm") (p-line 68) (p-return-empty))))

(p-sub pl-get_isarev
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-line 73)
      (p-tail-value (make-p-box (make-array 0 :adjustable t :fill-pointer 0))))))

(p-eval-always (p-note-inc "strict"))

(p-sub pl-is_universal
  (&rest %_args)
  (:returns :num :wantarray-insensitive t :writes-args nil :needs (:nonlocal_exit.return))
  (p-raw-params (($class :scalar))
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 77)
        (p-if (p-str-eq $class "UNIVERSAL") (p-return 1))
        (p-line 78)
        (p-line 79)
        (p-foreach-raw ($u (p-cast-@ "UNIVERSAL::ISA" (p-symref-site)))
          :my
          t
          (p-line 80)
          (p-if (p-str-eq $u $class) (p-return 1)))
        (p-line 82)
        (p-caller-ctx (p-tail-value 0))))))

(p-sub pl-invalidate_all_method_caches
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/mro.pm") (p-line 86) (p-return-empty))))

(p-sub pl-method_changed_in
  (&rest %_args)
  (:writes-args nil :needs ())
  (p-args-body (block nil (p-file "lib/mro.pm") (p-line 87) (p-return-empty))))

(p-eval-always (p-note-inc "strict"))

(p-sub pl-_c3_linearize
  (&rest %_args)
  (:writes-args nil
    :needs (:nonlocal_exit.die :nonlocal_exit.loop_control :nonlocal_exit.return))
  (p-args-body :copy (block nil
      (p-let (($class :box (make-p-box nil)) ($seen :box (make-p-box nil)))
        (p-scalar-ctx (p-list-= (vector $class $seen) @_))
        (p-file "lib/mro.pm")
        (p-void-ctx (p-line 93)
          (p-line 97)
          (p-my-= $seen
            (make-p-box (p-hash (p-cast-% (p-|| $seen (make-p-box (p-hash))) :rvalue))))
          (p-line 98)
          (p-if (p-post++ (p-gethash-deref-box $seen $class))
            (progn (p-line 99)
              (p-die :loc
                "lib/mro.pm line 99"
                (p-string-concat "Recursive inheritance detected in package '"
                  $class
                  (p-esc "'\\n")))))
          (p-line 102)
          (p-let ((@parents :array (make-array 0 :adjustable t :fill-pointer 0)))
            (p-array-= @parents (p-cast-@ (p-string-concat $class "::ISA") :rvalue))
            (p-line 105)
            (p-if (p-! @parents) (p-return (make-p-box (p-array-init $class))))
            (p-line 111)
            (p-if (p-== @parents 1)
              (p-return
                (make-p-box
                  (p-array-init $class
                    (p-cast-@
                      (p-scalar-ctx (mro::pl-_c3_linearize (p-aref-argbox @parents 0) $seen))
                      :rvalue)))))
            (p-line 113)
            (p-let ((@seqs :array (make-array 0 :adjustable t :fill-pointer 0)))
              (p-array-= @seqs
                (p-map
                  (lambda ($_)
                    (p-line 113)
                    (make-p-box
                      (p-array-init
                        (p-cast-@ (p-scalar-ctx (mro::pl-_c3_linearize $_ $seen)) :rvalue))))
                  @parents))
              (p-line 114)
              (p-push @seqs (make-p-box (p-array-init @parents)))
              (p-line 116)
              (p-let ((@result :array (make-array 0 :adjustable t :fill-pointer 0)))
                (p-array-= @result (vector $class))
                (p-line 117)
                (p-while 1
                  (p-line 118)
                  (p-array-= @seqs
                    (p-grep (lambda ($_) (p-line 118) (p-scalar (p-cast-@ $_ :rvalue))) @seqs))
                  (p-line 119)
                  (p-if (p-! @seqs) (p-last))
                  (p-line 122)
                  (p-let (($cand :box (make-p-box nil)))
                    (p-line 123)
                    (p-foreach ($seq @seqs)
                      :my
                      t
                      (p-line 124)
                      (p-let (($head :box (make-p-box nil)))
                        (p-my-= $head (p-aref-deref $seq 0))
                        (p-line 125)
                        (p-let (($in_tail :scalar 0))
                          (p-line 126)
                          (p-foreach ($s @seqs)
                            :my
                            t
                            (p-line 127)
                            (p-foreach-range-raw ($i 1 (p-array-last-index $s))
                              :my
                              t
                              (p-line 128)
                              (p-if (p-str-eq (p-aref-deref $s $i) $head)
                                (progn (p-line 128) (setf $in_tail 1) (p-line 128) (p-last))))
                            (p-line 130)
                            (p-if $in_tail (p-last)))
                          (p-line 132)
                          (p-if (p-! $in_tail)
                            (progn (p-line 132) (p-my-= $cand $head) (p-line 132) (p-last))))))
                    (p-line 135)
                    (p-if (p-! (p-defined $cand))
                      (p-die :loc
                        "lib/mro.pm line 135"
                        (p-string-concat "Inconsistent hierarchy during C3 merge of '"
                          $class
                          (p-esc "'\\n"))))
                    (p-line 138)
                    (p-push @result $cand)
                    (p-line 141)
                    (p-foreach ($seq @seqs)
                      :my
                      t
                      (p-line 142)
                      (p-if
                        (p-&& (p-cast-@ $seq :rvalue) (p-str-eq (p-aref-deref $seq 0) $cand))
                        (p-shift (p-cast-@ $seq))))))
                (p-line 146)
                (p-caller-ctx (p-tail-value (p-backslash @result)))))))))))

(p-sub pl-_croak_at_wrapper
  (&rest %_args)
  (:writes-args nil :needs (:nonlocal_exit.die))
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 170)
        (p-let ((@at :array (make-array 0 :adjustable t :fill-pointer 0)))
          (p-array-= @at (p-aref-deref (p-list-ctx (p-caller 1)) (vector 1 2)))
          (p-line 171)
          (p-caller-ctx
            (p-die :loc
              "lib/mro.pm line 171"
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
      (p-void-ctx (p-line 175)
        (p-let (($class :box (make-p-box nil)))
          (p-my-= $class (p-|| (p-ref $self) $self))
          (p-line 176)
          (p-let (($fq :str (%pcl-to-string-strict (p-undef) "$fq")))
            (p-line 176)
            (p-let (($found :box (make-p-box nil)))
              (p-my-= $found 0)
              (p-line 177)
              (p-let (($i :scalar 1))
                (p-for ()
                  (t)
                  ((p-incf-raw $i :numeric))
                  (p-line 178)
                  (p-let ((@c :array (make-array 0 :adjustable t :fill-pointer 0)))
                    (p-array-= @c (p-list-ctx (p-caller $i)))
                    (p-line 179)
                    (p-if (p-! @c)
                      (mro::pl-_croak_at_wrapper
                        "next::method/next::can/maybe::next::method must be used in method context"))
                    (p-line 181)
                    (p-let (($sub :box (make-p-box nil)))
                      (p-my-= $sub (p-aref @c 3))
                      (p-line 182)
                      (p-if
                        (p-|| (p-|| (p-! (p-defined $sub)) (p-str-eq $sub "(eval)"))
                          (p-str-eq $sub "DB::sub"))
                        (p-next))
                      (p-line 183)
                      (p-if (p-str-eq (p-substr $sub -10) "::__ANON__") (p-next))
                      (p-line 184)
                      (p-if (p-== (p-pre++ $found) 2)
                        (progn (p-line 184)
                          (setf $fq (%pcl-to-string-strict $sub "$fq"))
                          (p-line 184)
                          (p-last)))))))
              (p-line 186)
              (p-let (($sep :num (%pcl-to-number-strict (p-rindex $fq "::") "$sep")))
                (p-line 187)
                (p-if (p-< $sep 0)
                  (mro::pl-_croak_at_wrapper
                    "next::method/next::can/maybe::next::method cannot find enclosing method"))
                (p-line 189)
                (p-let (($stash :str (%pcl-to-string-strict (p-substr $fq 0 $sep) "$stash")))
                  (p-line 190)
                  (p-let (($name :box (make-p-box nil)))
                    (p-my-= $name (p-substr $fq (p-+ $sep 2)))
                    (p-line 191)
                    (p-let (($linear :box (make-p-box nil)))
                      (p-my-= $linear (p-scalar-ctx (mro::pl-_c3_cached $class)))
                      (p-line 192)
                      (p-let (($i :box (make-p-box nil)))
                        (p-my-= $i 0)
                        (p-line 193)
                        (p-while
                          (p-&& (p-< $i (p-cast-@ $linear :strict))
                            (p-str-ne (p-aref-deref $linear $i :strict-lv) $stash))
                          (p-line 193)
                          (p-post++ $i))
                        (p-line 194)
                        (p-line 195)
                        (p-foreach
                          ($c
                            (p-aslice (p-cast-@ $linear)
                              (p-.. (p-+ $i 1) (p-array-last-index $linear))))
                          :dyn
                          t
                          :my
                          t
                          (p-line 196)
                          (p-if (p-coderef-defined-p (p-string-concat $c "::" $name))
                            (p-return (p-backslash-sub-ref (p-string-concat $c "::" $name)))))
                        (p-line 198)
                        (p-if $throw_nomethod
                          (mro::pl-_croak_at_wrapper
                            (p-string-concat "No next::method '" $name "' found for " $class)))
                        (p-line 199)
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
    (block nil (p-file "lib/mro.pm") (p-line 205) (mro::pl-_nextcan (p-aref-argbox @_ 0) 0))))

(p-sub pl-method
  (&rest %_args)
  (:writes-args t :needs (:nonlocal_exit.goto))
  (p-args-body
    (block nil
      (p-file "lib/mro.pm")
      (p-void-ctx (p-line 208)
        (p-let (($method :box (make-p-box nil)))
          (p-my-= $method (p-scalar-ctx (mro::pl-_nextcan (p-aref-argbox @_ 0) 1)))
          (p-line 209)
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
      (p-void-ctx (p-line 216)
        (p-let (($method :box (make-p-box nil)))
          (p-my-= $method (p-scalar-ctx (mro::pl-_nextcan (p-aref-argbox @_ 0) 0)))
          (p-line 217)
          (p-if (p-defined $method) (p-goto-sub (p-get-coderef $method)))
          (p-line 218)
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

(p-line 221)

(p-unit-value
1
)

