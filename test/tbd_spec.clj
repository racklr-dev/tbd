;; tbd-spec — the writ spec. States what the pure functions mean and
;; lets writ test the laws over generated inputs.
(ns tbd-spec
  (:require [writ.spec :refer [spec ann law graph refine]]))

(spec tbd.pure {:require :tested})

(ann subst          [String (Map Keyword String) -> String])
(ann table-row [Line -> Cells])
(ann examples->rows [Table -> Bindings])

(refine Bindings (Vec (Map Keyword String)))
(refine Cells (Vec String))
(refine Line String)
(refine Table (Vec (Vec String)))

;; subst replaces every <k> placeholder with the binding's value, for an
;; identifier k (a Nat here; arbitrary strings don't round-trip through keyword)
(law subst-replaces (forall [k Nat, v String]
  (= v (subst (str "<" k ">") {(keyword (str k)) v}))))

;; table-row trims and drops the blank cells around a row's pipes
(law table-row-splits (forall [a Nat, b Nat]
  (= [(str a) (str b)] (table-row (str "| " a " | " b " |")))))

;; examples->rows keys one binding per data row by the header
(law examples-keyed (forall [h Nat, d String]
  (= [{(keyword (str h)) d}] (examples->rows [[(str h)] [d]]))))
