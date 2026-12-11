(common-lisp:in-package :%godot)


(defgproperty visual-shader-group+group-name 'visual-shader-group :get
 'visual-shader-group+get-group-name :set 'visual-shader-group+set-group-name)

(defgproperty visual-shader-group+input-port-count 'visual-shader-group :get
 'visual-shader-group+get-input-port-count :set
 'visual-shader-group+set-input-port-count)

(defgproperty visual-shader-group+output-port-count 'visual-shader-group :get
 'visual-shader-group+get-output-port-count :set
 'visual-shader-group+set-output-port-count)