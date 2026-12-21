(in-package #:coalton-native-tests)

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel
  (declare list->ordmap (Ord :k => List #[:k :v] -> ordmap:OrdMap :k :v))
  (define (list->ordmap xs)
    (iter:collect!
     (iter:into-iter
      (the (List #[:a :b]) xs))))

  (declare ordmap->list (ordmap:OrdMap :k :v -> List #[:k :v]))
  (define (ordmap->list m) (iter:collect! (iter:into-iter m)))
  )

(define-test ordmap-basic-test ()
  (is (== (ordmap:lookup (the (ordmap:OrdMap Integer String) ordmap:empty) 0)
          None))

  (is (== (let ((t (ordmap:insert ordmap:empty 0 "Zero")))
            (ordmap:lookup t 0))
          (Some "Zero")))

  (is (== (let ((t (ordmap:insert ordmap:empty 0 "Zero")))
            (ordmap:lookup t 1))
          None))

  (is (== (let ((t (ordmap:insert ordmap:empty 0 "Zero"))
                (t2 (ordmap:insert t 0 "Null")))
            (ordmap:lookup t2 0))
          (Some "Null")))

  (is (== (let ((t (ordmap:insert ordmap:empty 0 "Zero"))
                (t2 (ordmap:adjoin t 0 "Null")))
            (ordmap:lookup t2 0))
          (Some "Zero")))

  (is (== (let ((t (ordmap:insert ordmap:empty 0 "Zero"))
                (t2 (ordmap:replace t 0 "Null")))
            (ordmap:lookup t2 0))
          (Some "Null")))

  (is (== (let ((t (ordmap:insert ordmap:empty 0 "Zero"))
                (t2 (ordmap:replace t 1 "One")))
            (ordmap:lookup t2 1))
          None))

  (let ((src (the (ordmap:OrdMap Integer String)
                  (iter:collect!
                   (iter:into-iter
                    [#[0 "Zero"]
                     #[1 "One"]
                     #[2 "Two"]]))))
        (a (ordmap:remove src 1))
        (b (ordmap:remove src 3)))
    (is (== [(ordmap:lookup a 0)
             (ordmap:lookup a 1)
             (ordmap:lookup a 2)]
            [(Some "Zero") None (Some "Two")]))
    (is (== [(ordmap:lookup b 0)
             (ordmap:lookup b 1)
             (ordmap:lookup b 2)]
            [(Some "Zero") (Some "One") (Some "Two")]))

    (is (== (let ((t (ordmap:remove src 1))
                  (t2 (ordmap:remove t 2))
                  (t3 (ordmap:insert t2 1 "Eins")))
              [(ordmap:lookup t3 0)
               (ordmap:lookup t3 1)
               (ordmap:lookup t3 2)])
            [(Some "Zero") (Some "Eins") None])))

  (let ((src (list->ordmap [#[1 "One"]
                            #[2 "Two"]
                            #[3 "Three"]
                            #[4 "Four"]
                            #[5 "Five"]
                            #[6 "Six"]
                            #[7 "Seven"]])))
    (is (== (let ((a (ordmap:adjoin src 10 "Zehn"))
                  (b (ordmap:remove a 3))
                  (c (ordmap:remove b 7))
                  (d (ordmap:insert c 8 "Acht"))
                  (e (ordmap:remove d 1))
                  (f (ordmap:adjoin e 8 "Otto"))
                  (g (ordmap:remove f 10))
                  (h (ordmap:adjoin g 7 "Sieben"))
                  (i (ordmap:remove h 5)))
              (ordmap->list i))
            [#[2 "Two"]
             #[4 "Four"]
             #[6 "Six"]
             #[7 "Sieben"]
             #[8 "Acht"]])))

  ;; update
  (let ((src (list->ordmap [#[1 "One"]
                            #[2 "Two"]
                            #[3 "Three"]
                            #[4 "Four"]])))
    (let (values m v) = (ordmap:update src 4 (fn (prev) (values (Some "Quatre") prev))))
    (is (== (ordmap->list m)
            (the (List #[Integer String])
                 [#[1 "One"]
                  #[2 "Two"]
                  #[3 "Three"]
                  #[4 "Quatre"]])))
    (is (== v (Some "Four")))
    (let (values m v) = (ordmap:update src 5 (fn (prev) (values (Some "Cinq") prev))))
    (is (== (ordmap->list m)
            (the (List #[Integer String])
                 [#[1 "One"]
                  #[2 "Two"]
                  #[3 "Three"]
                  #[4 "Four"]
                  #[5 "Cinq"]])))
    (is (== v None))
    (let (values m v) =
      (ordmap:update src 3 (fn (v)
                             (match v
                               ((None) (values (Some "Fill")
                                               True))
                               ((Some _) (values v False))))))
    (is (== (ordmap->list m)
            (the (List #[Integer String])
                 [#[1 "One"]
                  #[2 "Two"]
                  #[3 "Three"]
                  #[4 "Four"]])))
    (is (== v False))
    (let (values m v) =
      (ordmap:update src 5 (fn (v)
                             (match v
                               ((None) (values (Some "Fill")
                                               True))
                               ((Some _) (values v False))))))
    (is (== (ordmap->list m)
            (the (List #[Integer String])
                 [#[1 "One"]
                  #[2 "Two"]
                  #[3 "Three"]
                  #[4 "Four"]
                  #[5 "Fill"]])))
    (is (== v True)))
  )

(define-test ordmap-count-across-edits ()
  (let original = (the (ordmap:OrdMap Integer Integer)
                       [2 => 20 1 => 10 3 => 30 1 => 40]))
  (let added = (ordmap:insert original 4 40))
  (let changed = (ordmap:replace added 2 22))
  (let (values deleted _) = (ordmap:update changed 1 (fn (v) (values None v))))
  (is (== 3 (ordmap:count original)))
  (is (== 4 (ordmap:count changed)))
  (is (== 3 (ordmap:count (map 1+ deleted))))
  (is (== (Some 3) (iter:size-hint (ordmap:keys deleted))))
  (is (== 2 (ordmap:count (ordmap:remove deleted 3)))))

(define-test ordmap-neighbors-test ()
  ;; min/max key
  (let ((src (list->ordmap [#[1 "One"]
                            #[2 "Two"]
                            #[3 "Three"]
                            #[4 "Four"]
                            #[5 "Five"]
                            #[6 "Six"]
                            #[7 "Seven"]])))
    (is (== (ordmap:max-key-entry src)
            (Some #[7 "Seven"])))
    (is (== (ordmap:min-key-entry src)
            (Some #[1 "One"]))))
  (is (== (ordmap:max-key-entry (ordmap:insert ordmap:empty 1 "One"))
          (Some #[1 "One"])))
  (is (== (ordmap:min-key-entry (ordmap:insert ordmap:empty 1 "One"))
          (Some #[1 "One"])))
  (is (== (ordmap:max-key-entry (the (ordmap:OrdMap Integer String)
                                     ordmap:empty))
          None))
  (is (== (ordmap:min-key-entry (the (ordmap:OrdMap Integer String)
                                     ordmap:empty))
          None))

  ;; neighbors
  (let ((src (list->ordmap [#[1 "One"]
                            #[3 "Three"]
                            #[5 "Five"]
                            #[7 "Seven"]
                            #[9 "Nine"]])))
    (is (== (ordmap:lookup-neighbors src 0)
            #[None None (Some #[1 "One"])]))
    (is (== (ordmap:lookup-neighbors src 1)
            #[None (Some #[1 "One"]) (Some #[3 "Three"])]))
    (is (== (ordmap:lookup-neighbors src 2)
            #[(Some #[1 "One"]) None (Some #[3 "Three"])]))
    (is (== (ordmap:lookup-neighbors src 3)
            #[(Some #[1 "One"]) (Some #[3 "Three"]) (Some #[5 "Five"])]))
    (is (== (ordmap:lookup-neighbors src 4)
            #[(Some #[3 "Three"]) None (Some #[5 "Five"])]))
    (is (== (ordmap:lookup-neighbors src 5)
            #[(Some #[3 "Three"]) (Some #[5 "Five"]) (Some #[7 "Seven"])]))
    (is (== (ordmap:lookup-neighbors src 6)
            #[(Some #[5 "Five"]) None (Some #[7 "Seven"])]))
    (is (== (ordmap:lookup-neighbors src 7)
            #[(Some #[5 "Five"]) (Some #[7 "Seven"]) (Some #[9 "Nine"])]))
    (is (== (ordmap:lookup-neighbors src 8)
            #[(Some #[7 "Seven"]) None (Some #[9 "Nine"])]))
    (is (== (ordmap:lookup-neighbors src 9)
            #[(Some #[7 "Seven"]) (Some #[9 "Nine"]) None]))
    (is (== (ordmap:lookup-neighbors src 10)
            #[(Some #[9 "Nine"]) None None])))

  ;; edge cases
  (is (== (ordmap:lookup-neighbors (the (ordmap:OrdMap Integer String)
                                        ordmap:Empty)
                                   1)
          #[None None None]))
  (is (== (let ((a (ordmap:insert ordmap:Empty 1 "One")))
            (ordmap:lookup-neighbors a 1))
          #[None (Some #[1 "One"]) None]))
  )

(define-test ordmap-set-test ()
  (let a = (the (ordmap:OrdMap Integer String)
                (list->ordmap
                 [#[1 "Ichi"]
                  #[4 "Yon"]
                  #[5 "Go"]
                  #[9 "Kyuu"]
                  #[10 "Juu"]
                  #[14 "Juuyon"]])))
  (let b = (the (ordmap:OrdMap Integer String)
                (list->ordmap
                 [#[2 "Dul"]
                  #[3 "Set"]
                  #[5 "Daseot"]
                  #[7 "Ilgop"]
                  #[9 "Ahop"]
                  #[13 "Yeolset"]])))

  (is (== (ordmap->list (ordmap:union a b))
          [#[1 "Ichi"]
           #[2 "Dul"]
           #[3 "Set"]
           #[4 "Yon"]
           #[5 "Go"]
           #[7 "Ilgop"]
           #[9 "Kyuu"]
           #[10 "Juu"]
           #[13 "Yeolset"]
           #[14 "Juuyon"]]))
  (is (== (ordmap->list (ordmap:union b a))
          [#[1 "Ichi"]
           #[2 "Dul"]
           #[3 "Set"]
           #[4 "Yon"]
           #[5 "Daseot"]
           #[7 "Ilgop"]
           #[9 "Ahop"]
           #[10 "Juu"]
           #[13 "Yeolset"]
           #[14 "Juuyon"]]))

  (is (== (ordmap->list (ordmap:intersection a b))
          [#[5 "Go"] #[9 "Kyuu"]]))
  (is (== (ordmap->list (ordmap:intersection b a))
          [#[5 "Daseot"] #[9 "Ahop"]]))

  (is (== (ordmap->list (ordmap:difference a b))
          [#[1 "Ichi"]
           #[4 "Yon"]
           #[10 "Juu"]
           #[14 "Juuyon"]]))

  (is (== (ordmap->list (ordmap:xor b a))
          [#[1 "Ichi"]
           #[2 "Dul"]
           #[3 "Set"]
           #[4 "Yon"]
           #[7 "Ilgop"]
           #[10 "Juu"]
           #[13 "Yeolset"]
           #[14 "Juuyon"]]))
  )

(define-test ordmap-instance-test ()
  (let a = (the (ordmap:OrdMap Integer String)
                (list->ordmap
                 [#[0 "Ling"]
                  #[1 "Yi"]
                  #[2 "Er"]
                  #[3 "San"]
                  #[4 "Si"]])))

  (is (== (map string:reverse a)
          (list->ordmap
           [#[0 "gniL"]
            #[1 "iY"]
            #[2 "rE"]
            #[3 "naS"]
            #[4 "iS"]])))
  )

(define-test ordmap-map-then-update-test ()
  "A mapped map stays balanced, so later updates and lookups still work."
  (let src = (ordmap:remove (the (ordmap:OrdMap Integer Integer)
                                 (list->ordmap [#[1 1] #[2 2] #[3 3]]))
                            1))
  (let updated = (ordmap:insert (map (fn (x) (* x 10)) src) 4 40))
  (is (== (ordmap:lookup updated 4) (Some 40)))
  (is (== (ordmap->list updated) [#[2 20] #[3 30] #[4 40]])))

(define-test ordmap-show ()
  (is (== "#<OrdMap [1 => 10]>"
          (show-as-string (the (ordmap:OrdMap Integer Integer)
                               (ordmap:insert ordmap:empty 1 10)))))
  (let m = (the (ordmap:OrdMap Integer Integer)
                (list->ordmap
                 [#[3 30]
                  #[1 10]
                  #[2 20]])))
  (is (== "#<OrdMap [=>]>"
          (show-as-string (the (ordmap:OrdMap Integer Integer)
                               ordmap:empty))))
  (is (== "#<OrdMap [1 => 10 2 => 20 3 => 30]>"
          (show-as-string m))))

(coalton-toplevel
  (define-type OrdMapSearchKey
    (OrdMapSearchKey Integer String))
  (define (ordmap-search-key-number (OrdMapSearchKey k _)) k)
  (define-instance (Eq OrdMapSearchKey)
    (define (== a b)
      (== (ordmap-search-key-number a) (ordmap-search-key-number b))))
  (define-instance (Ord OrdMapSearchKey)
    (define (<=> a b)
      (<=> (ordmap-search-key-number a) (ordmap-search-key-number b)))))

(define-test ordmap-search-key-ties ()
  "Equal search keys need no value and retain the existing tie policies."
  (let original = (OrdMapSearchKey 3 "stored"))
  (let search = (OrdMapSearchKey 3 "search"))
  (let src = (ordmap:insert ordmap:empty original "old"))
  (is (== (ordmap:lookup src search) (Some "old")))
  (match (ordmap:lookup-neighbors src search)
    (#[(None) (Some #[(OrdMapSearchKey _ label) v]) (None)]
     (is (== label "stored"))
     (is (== v "old")))
    (_ (is False)))
  (let calls = (cell:new 0))
  (let (values updated previous) =
    (ordmap:update src search
                   (fn (old)
                     (cell:increment! calls)
                     (values (Some "new") old))))
  (is (== (cell:read calls) 1))
  (is (== previous (Some "old")))
  (match (ordmap->list updated)
    ((Cons #[(OrdMapSearchKey _ label) v] (Nil))
     (is (== label "search"))
     (is (== v "new")))
    (_ (is False)))
  (is (== (ordmap:lookup src search) (Some "old")))
  (is (ordmap:empty? (ordmap:remove updated original)))
  (let (values missing aux) =
    (ordmap:update src (OrdMapSearchKey 4 "absent")
                   (fn (old)
                     (cell:increment! calls)
                     (values old "aux"))))
  (is (== (cell:read calls) 2))
  (is (== aux "aux"))
  (is (lisp (-> Boolean) (src missing) (cl:eq src missing))))
