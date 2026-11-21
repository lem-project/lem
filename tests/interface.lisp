(defpackage :lem-tests/interface
  (:use :cl :rove :lem))
(in-package :lem-tests/interface)

(deftest set-frame-color-default-is-noop
  (lem-fake-interface:with-fake-interface ()
    (ok (null (set-frame-color :dark))
        "set-frame-color returns NIL on frontends that don't implement it")
    (ok (null (set-frame-color :light))
        "set-frame-color returns NIL for :light as well")))

(deftest nested-with-implementation-gives-threads-the-inner-one
  (let ((outer (make-instance 'lem-fake-interface:fake-interface))
        (inner (make-instance 'lem-fake-interface:fake-interface)))
    (with-implementation outer
      (let ((outer-bindings (length bt2:*default-special-bindings*)))
        (with-implementation inner
          (ok (eq inner (bt2:join-thread (bt2:make-thread #'implementation))))
          (testing "the outer entry is replaced, so that a bordeaux-threads
that binds every entry in order agrees"
            (ok (= outer-bindings
                   (length bt2:*default-special-bindings*)))))))))
