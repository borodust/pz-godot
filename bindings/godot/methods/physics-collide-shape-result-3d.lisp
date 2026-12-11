(common-lisp:in-package :%godot)


(defgmethod
 (physics-collide-shape-result-3d+get-max-collisions :class
  'physics-collide-shape-result-3d :bind "get_max_collisions" :hash 3905245786)
 int)

(defgmethod
 (physics-collide-shape-result-3d+set-max-collisions :class
  'physics-collide-shape-result-3d :bind "set_max_collisions" :hash 1286410249)
 :void (max-collisions int))

(defgmethod
 (physics-collide-shape-result-3d+get-collision-count :class
  'physics-collide-shape-result-3d :bind "get_collision_count" :hash
  3905245786)
 int)

(defgmethod
 (physics-collide-shape-result-3d+get-point-on-queried-shape :class
  'physics-collide-shape-result-3d :bind "get_point_on_queried_shape" :hash
  711720468)
 vector-3 (collision-index int))

(defgmethod
 (physics-collide-shape-result-3d+get-point-on-colliding-shape :class
  'physics-collide-shape-result-3d :bind "get_point_on_colliding_shape" :hash
  711720468)
 vector-3 (collision-index int))