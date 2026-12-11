(common-lisp:in-package :%godot)


(defgproperty box-container+alignment 'box-container :get
 'box-container+get-alignment :set 'box-container+set-alignment)

(defgproperty box-container+vertical 'box-container :get
 'box-container+is-vertical :set 'box-container+set-vertical)

(defgproperty box-container+reverse-sort 'box-container :get
 'box-container+is-reverse-sort :set 'box-container+set-reverse-sort)