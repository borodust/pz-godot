(common-lisp:in-package :%godot)


(defgmethod
 (physics-collide-shape-result-2d+get-max-collisions :class
  'physics-collide-shape-result-2d :bind "get_max_collisions" :hash 3905245786)
 int)

(defgmethod
 (physics-collide-shape-result-2d+set-max-collisions :class
  'physics-collide-shape-result-2d :bind "set_max_collisions" :hash 1286410249)
 :void (max-collisions int))

(defgmethod
 (physics-collide-shape-result-2d+get-collision-count :class
  'physics-collide-shape-result-2d :bind "get_collision_count" :hash
  3905245786)
 int)

(defgmethod
 (physics-collide-shape-result-2d+get-point-on-queried-shape :class
  'physics-collide-shape-result-2d :bind "get_point_on_queried_shape" :hash
  2299179447)
 vector-2 (collision-index int))

(defgmethod
 (physics-collide-shape-result-2d+get-point-on-colliding-shape :class
  'physics-collide-shape-result-2d :bind "get_point_on_colliding_shape" :hash
  2299179447)
 vector-2 (collision-index int))