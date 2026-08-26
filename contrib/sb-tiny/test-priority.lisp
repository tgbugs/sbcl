;;;; Pin down how foreign symbols statically linked into the runtime
;;;; interact with same-named symbols from a shared object loaded later
;;;; with LOAD-SHARED-OBJECT, so that the static executable series keeps
;;;; the behavior SBCL had before it (upstream, and the series up to its
;;;; 2.6.2 version, before FIND-FOREIGN-SYMBOL-ADDRESS was reordered to
;;;; consult the linkage table first):
;;;;
;;;;  * Address lookups follow dlsym, which searches loaded shared objects
;;;;    before the runtime: FIND-FOREIGN-SYMBOL-ADDRESS returns the shadow
;;;;    library's definition, the same as FIND-DYNAMIC-FOREIGN-SYMBOL-ADDRESS.
;;;;  * Calls and variable references keep using the statically linked
;;;;    definitions: prelinked linkage-table entries are never re-pointed,
;;;;    not by LOAD-SHARED-OBJECT, a full UPDATE-ALIEN-LINKAGE-TABLE rescan,
;;;;    or the reinit after restarting a saved core.
;;;;
;;;; Driven by test-static.sh, which runs this file in a runtime that has
;;;; libsb-tiny.a and the prelink override linked in (dynamically, so that
;;;; dlopen works), with a core in which sb-tiny.lisp is already loaded.
;;;;
;;;; Environment:
;;;;   SB_TINY_SHADOW          path of libsb-tiny-shadow.so (tiny-shadow.c)
;;;;   SB_TINY_PRIORITY_SCRIPT this file, reloaded by the saved core
;;;;   SB_TINY_PRIORITY_PHASE  "load": record the static addresses, load
;;;;                           the shadow library, check, and save a core
;;;;                           to SB_TINY_PRIORITY_CORE;
;;;;                           "restart": run in that saved core, after the
;;;;                           shadow library has been reopened, and check again.
;;;; Exits 0 iff every check passed.

(defpackage :sb-tiny-priority-test (:use :common-lisp))
(in-package :sb-tiny-priority-test)

(defvar *symbols* '("tiny_add" "tiny_mul" "tiny_answer"))
(defvar *static-addresses*)             ; recorded in phase "load"
(defvar *failed* nil)

(defun check (description ok)
  (format t "~:[FAIL~;ok  ~] ~A~%" ok description)
  (unless ok (setf *failed* t)))

(defun addresses ()
  (mapcar #'sb-sys:find-foreign-symbol-address *symbols*))

(defun check-priority (when)
  (let ((dynamic (mapcar #'sb-sys:find-dynamic-foreign-symbol-address *symbols*)))
    (check (format nil "~A: dlsym finds the shadow library's definitions" when)
           (and (every #'integerp dynamic)
                (notany #'eql dynamic *static-addresses*)))
    (check (format nil "~A: FIND-FOREIGN-SYMBOL-ADDRESS follows dlsym (shadow wins)" when)
           (equal (addresses) dynamic)))
  (check (format nil "~A: linkage table entries still hold the static addresses" when)
         (equal (mapcar #'sb-sys:find-linkage-table-foreign-symbol-address *symbols*)
                *static-addresses*))
  (check (format nil "~A: calls and variable reads use the static definitions" when)
         (and (eql (sb-tiny:tiny-add 2 3) 5)
              (eql (sb-tiny:tiny-mul 6 7) 42)
              (eql sb-tiny:tiny-answer 42))))

(defun finish ()
  (format t "sb-tiny priority test (~A): ~:[PASS~;FAIL~]~%"
          (sb-ext:posix-getenv "SB_TINY_PRIORITY_PHASE") *failed*)
  (sb-ext:exit :code (if *failed* 1 0) :abort t))

(let ((phase (sb-ext:posix-getenv "SB_TINY_PRIORITY_PHASE"))
      (shadow (sb-ext:posix-getenv "SB_TINY_SHADOW")))
  (cond
    ((equal phase "load")
     (setf *static-addresses* (addresses))
     (check "before: all three symbols have addresses" (every #'integerp *static-addresses*))
     (check "before: they are the linkage table's (static) addresses"
            (equal (mapcar #'sb-sys:find-linkage-table-foreign-symbol-address *symbols*)
                   *static-addresses*))
     (check "before: sb-tiny works" (sb-tiny:tiny-test))
     (sb-alien:load-shared-object shadow)
     (check-priority "after LOAD-SHARED-OBJECT")
     (sb-sys:update-alien-linkage-table t)
     (check-priority "after a full linkage-table rescan")
     (when *failed* (finish))
     (sb-ext:save-lisp-and-die (sb-ext:posix-getenv "SB_TINY_PRIORITY_CORE")
                               :toplevel (lambda ()
                                           (load (sb-ext:posix-getenv "SB_TINY_PRIORITY_SCRIPT"))
                                           (finish))))
    ((equal phase "restart")
     (check "restart: shadow library was reopened"
            (find shadow sb-sys:*shared-objects*
                  :key #'sb-alien::shared-object-namestring :test #'equal))
     (check-priority "after restart"))
    (t (error "SB_TINY_PRIORITY_PHASE must be \"load\" or \"restart\", not ~S" phase))))

(unless (equal (sb-ext:posix-getenv "SB_TINY_PRIORITY_PHASE") "load")
  (finish))
