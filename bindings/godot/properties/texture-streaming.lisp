(common-lisp:in-package :%godot)


(defgproperty texture-streaming+min-lod-override 'texture-streaming :get
 'texture-streaming+get-min-lod-override :set
 'texture-streaming+set-min-lod-override)

(defgproperty texture-streaming+max-lod-override 'texture-streaming :get
 'texture-streaming+get-max-lod-override :set
 'texture-streaming+set-max-lod-override)

(defgproperty texture-streaming+memory-budget-mb-override 'texture-streaming
 :get 'texture-streaming+get-memory-budget-mb-override :set
 'texture-streaming+set-memory-budget-mb-override)