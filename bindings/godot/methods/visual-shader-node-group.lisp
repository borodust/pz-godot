(common-lisp:in-package :%godot)


(defgmethod
 (visual-shader-node-group+set-group :class 'visual-shader-node-group :bind
  "set_group" :hash 3093265740)
 :void (group visual-shader-group))

(defgmethod
 (visual-shader-node-group+get-group :class 'visual-shader-node-group :bind
  "get_group" :hash 1230504110)
 visual-shader-group)