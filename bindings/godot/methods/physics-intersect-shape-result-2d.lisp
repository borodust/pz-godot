(common-lisp:in-package :%godot)


(defgmethod
 (physics-intersect-shape-result-2d+get-max-intersections :class
  'physics-intersect-shape-result-2d :bind "get_max_intersections" :hash
  3905245786)
 int)

(defgmethod
 (physics-intersect-shape-result-2d+set-max-intersections :class
  'physics-intersect-shape-result-2d :bind "set_max_intersections" :hash
  1286410249)
 :void (max-intersections int))

(defgmethod
 (physics-intersect-shape-result-2d+get-intersection-count :class
  'physics-intersect-shape-result-2d :bind "get_intersection_count" :hash
  3905245786)
 int)

(defgmethod
 (physics-intersect-shape-result-2d+get-collider-id :class
  'physics-intersect-shape-result-2d :bind "get_collider_id" :hash 923996154)
 int (intersection-index int))

(defgmethod
 (physics-intersect-shape-result-2d+get-collider-rid :class
  'physics-intersect-shape-result-2d :bind "get_collider_rid" :hash 495598643)
 rid (intersection-index int))

(defgmethod
 (physics-intersect-shape-result-2d+get-collider :class
  'physics-intersect-shape-result-2d :bind "get_collider" :hash 3332903315)
 object (intersection-index int))

(defgmethod
 (physics-intersect-shape-result-2d+get-collider-shape :class
  'physics-intersect-shape-result-2d :bind "get_collider_shape" :hash
  923996154)
 int (intersection-index int))