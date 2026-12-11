(common-lisp:in-package :%godot)


(defgmethod
 (trail-3d+set-width :class 'trail-3d :bind "set_width" :hash 373806689) :void
 (width float))

(defgmethod
 (trail-3d+get-width :class 'trail-3d :bind "get_width" :hash 1740695150) float)

(defgmethod
 (trail-3d+set-width-curve :class 'trail-3d :bind "set_width_curve" :hash
  270443179)
 :void (curve curve))

(defgmethod
 (trail-3d+get-width-curve :class 'trail-3d :bind "get_width_curve" :hash
  2460114913)
 curve)

(defgmethod
 (trail-3d+set-emitting :class 'trail-3d :bind "set_emitting" :hash 2586408642)
 :void (emitting bool))

(defgmethod
 (trail-3d+is-emitting :class 'trail-3d :bind "is_emitting" :hash 36873697)
 bool)

(defgmethod
 (trail-3d+set-color :class 'trail-3d :bind "set_color" :hash 2920490490) :void
 (color color))

(defgmethod
 (trail-3d+get-color :class 'trail-3d :bind "get_color" :hash 3444240500) color)

(defgmethod
 (trail-3d+set-color-gradient :class 'trail-3d :bind "set_color_gradient" :hash
  2756054477)
 :void (gradient gradient))

(defgmethod
 (trail-3d+get-color-gradient :class 'trail-3d :bind "get_color_gradient" :hash
  132272999)
 gradient)

(defgmethod
 (trail-3d+set-material-mode :class 'trail-3d :bind "set_material_mode" :hash
  838352442)
 :void (material-mode line-base-3d+material-mode))

(defgmethod
 (trail-3d+get-material-mode :class 'trail-3d :bind "get_material_mode" :hash
  3506372543)
 line-base-3d+material-mode)

(defgmethod
 (trail-3d+set-material :class 'trail-3d :bind "set_material" :hash 1356176850)
 :void (material shader-material))

(defgmethod
 (trail-3d+get-material :class 'trail-3d :bind "get_material" :hash 953001827)
 shader-material)

(defgmethod
 (trail-3d+set-mesh-alignment :class 'trail-3d :bind "set_mesh_alignment" :hash
  1728914772)
 :void (alignment line-base-3d+mesh-alignment))

(defgmethod
 (trail-3d+get-mesh-alignment :class 'trail-3d :bind "get_mesh_alignment" :hash
  1842977196)
 line-base-3d+mesh-alignment)

(defgmethod
 (trail-3d+set-tiling-multiplier :class 'trail-3d :bind "set_tiling_multiplier"
  :hash 373806689)
 :void (tiling-multiplier float))

(defgmethod
 (trail-3d+get-tiling-multiplier :class 'trail-3d :bind "get_tiling_multiplier"
  :hash 1740695150)
 float)

(defgmethod
 (trail-3d+set-tiling-mode :class 'trail-3d :bind "set_tiling_mode" :hash
  3386846958)
 :void (tiling-mode line-base-3d+tiling-mode))

(defgmethod
 (trail-3d+get-tiling-mode :class 'trail-3d :bind "get_tiling_mode" :hash
  73744199)
 line-base-3d+tiling-mode)

(defgmethod (trail-3d+clear :class 'trail-3d :bind "clear" :hash 3218959716)
 :void)

(defgmethod
 (trail-3d+set-min-section-length :class 'trail-3d :bind
  "set_min_section_length" :hash 373806689)
 :void (min-section-length float))

(defgmethod
 (trail-3d+get-min-section-length :class 'trail-3d :bind
  "get_min_section_length" :hash 1740695150)
 float)

(defgmethod
 (trail-3d+set-limit-mode :class 'trail-3d :bind "set_limit_mode" :hash
  4181898111)
 :void (limit-mode trail-3d+limit-mode))

(defgmethod
 (trail-3d+get-limit-mode :class 'trail-3d :bind "get_limit_mode" :hash
  2679766905)
 trail-3d+limit-mode)

(defgmethod
 (trail-3d+set-lifetime :class 'trail-3d :bind "set_lifetime" :hash 373806689)
 :void (lifetime float))

(defgmethod
 (trail-3d+get-lifetime :class 'trail-3d :bind "get_lifetime" :hash 1740695150)
 float)

(defgmethod
 (trail-3d+set-max-length :class 'trail-3d :bind "set_max_length" :hash
  373806689)
 :void (max-length float))

(defgmethod
 (trail-3d+get-max-length :class 'trail-3d :bind "get_max_length" :hash
  1740695150)
 float)

(defgmethod
 (trail-3d+set-pin-uv :class 'trail-3d :bind "set_pin_uv" :hash 2586408642)
 :void (pin-uv bool))

(defgmethod
 (trail-3d+get-pin-uv :class 'trail-3d :bind "get_pin_uv" :hash 36873697) bool)

(defgmethod
 (trail-3d+get-current-length :class 'trail-3d :bind "get_current_length" :hash
  1740695150)
 float)