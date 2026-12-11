(common-lisp:in-package :%godot)


(defgproperty trail-3d+emitting 'trail-3d :get 'trail-3d+is-emitting :set
 'trail-3d+set-emitting)

(defgproperty trail-3d+limit-mode 'trail-3d :get 'trail-3d+get-limit-mode :set
 'trail-3d+set-limit-mode)

(defgproperty trail-3d+lifetime 'trail-3d :get 'trail-3d+get-lifetime :set
 'trail-3d+set-lifetime)

(defgproperty trail-3d+max-length 'trail-3d :get 'trail-3d+get-max-length :set
 'trail-3d+set-max-length)

(defgproperty trail-3d+width 'trail-3d :get 'trail-3d+get-width :set
 'trail-3d+set-width)

(defgproperty trail-3d+width-curve 'trail-3d :get 'trail-3d+get-width-curve
 :set 'trail-3d+set-width-curve)

(defgproperty trail-3d+color 'trail-3d :get 'trail-3d+get-color :set
 'trail-3d+set-color)

(defgproperty trail-3d+color-gradient 'trail-3d :get
 'trail-3d+get-color-gradient :set 'trail-3d+set-color-gradient)

(defgproperty trail-3d+mesh-alignment 'trail-3d :get
 'trail-3d+get-mesh-alignment :set 'trail-3d+set-mesh-alignment)

(defgproperty trail-3d+material-mode 'trail-3d :get 'trail-3d+get-material-mode
 :set 'trail-3d+set-material-mode)

(defgproperty trail-3d+material 'trail-3d :get 'trail-3d+get-material :set
 'trail-3d+set-material)

(defgproperty trail-3d+tiling-mode 'trail-3d :get 'trail-3d+get-tiling-mode
 :set 'trail-3d+set-tiling-mode)

(defgproperty trail-3d+tiling-multiplier 'trail-3d :get
 'trail-3d+get-tiling-multiplier :set 'trail-3d+set-tiling-multiplier)

(defgproperty trail-3d+pin-uv 'trail-3d :get 'trail-3d+get-pin-uv :set
 'trail-3d+set-pin-uv)

(defgproperty trail-3d+min-section-length 'trail-3d :get
 'trail-3d+get-min-section-length :set 'trail-3d+set-min-section-length)