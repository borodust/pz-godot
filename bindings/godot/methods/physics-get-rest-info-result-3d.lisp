(common-lisp:in-package :%godot)


(defgmethod
 (physics-get-rest-info-result-3d+get-point :class
  'physics-get-rest-info-result-3d :bind "get_point" :hash 3360562783)
 vector-3)

(defgmethod
 (physics-get-rest-info-result-3d+get-normal :class
  'physics-get-rest-info-result-3d :bind "get_normal" :hash 3360562783)
 vector-3)

(defgmethod
 (physics-get-rest-info-result-3d+get-collider-rid :class
  'physics-get-rest-info-result-3d :bind "get_collider_rid" :hash 2944877500)
 rid)

(defgmethod
 (physics-get-rest-info-result-3d+get-collider-id :class
  'physics-get-rest-info-result-3d :bind "get_collider_id" :hash 3905245786)
 int)

(defgmethod
 (physics-get-rest-info-result-3d+get-collider-shape :class
  'physics-get-rest-info-result-3d :bind "get_collider_shape" :hash 3905245786)
 int)

(defgmethod
 (physics-get-rest-info-result-3d+get-collider-velocity :class
  'physics-get-rest-info-result-3d :bind "get_collider_velocity" :hash
  3360562783)
 vector-3)