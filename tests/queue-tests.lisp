(in-package #:coalton-native-tests)

(named-readtables:in-readtable coalton:coalton)

(define-test queue-nil-elements ()
  (let q = (the (queue:Queue (List Integer)) [Nil [1] Nil]))
  (is (== (Some Nil) (queue:peek q)))
  (is (== (Some Nil) (queue:pop! q)))
  (is (== 2 (queue:length q)))
  (is (== (the (List (List Integer)) [[1] Nil])
          (iter:collect! (queue:items! q))))
  (is (== 0 (queue:length q)))
  (is (== None (queue:pop! q))))

(define-test queue-copy-empty ()
  (let q = (the (queue:Queue Boolean) []))
  (let copy = (queue:copy q))
  (is (queue:empty? copy))
  (queue:push! True copy)
  (is (== (Some True) (queue:pop! copy)))
  (is (queue:empty? q)))

(define-test queue-show ()
  (is (== "#<Queue []>"
          (show-as-string (the (queue:Queue Integer) (queue:new)))))
  (let q = (queue:new))
  (queue:push! 1 q)
  (is (== "#<Queue [1]>" (show-as-string q)))
  (queue:push! 2 q)
  (queue:push! 3 q)
  (is (== "#<Queue [1 2 3]>"
          (show-as-string q))))
