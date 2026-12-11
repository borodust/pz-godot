(common-lisp:in-package :%godot)


(defgmethod
 (physics-intersect-ray-result-3d+get-position :class
  'physics-intersect-ray-result-3d :bind "get_position" :hash 3360562783)
 vector-3)

(defgmethod
 (physics-intersect-ray-result-3d+get-normal :class
  'physics-intersect-ray-result-3d :bind "get_normal" :hash 3360562783)
 vector-3)

(defgmethod
 (physics-intersect-ray-result-3d+get-collider-rid :class
  'physics-intersect-ray-result-3d :bind "get_collider_rid" :hash 2944877500)
 rid)

(defgmethod
 (physics-intersect-ray-result-3d+get-collider-id :class
  'physics-intersect-ray-result-3d :bind "get_collider_id" :hash 3905245786)
 int)

(defgmethod
 (physics-intersect-ray-result-3d+get-collider :class
  'physics-intersect-ray-result-3d :bind "get_collider" :hash 1981248198)
 object)

(defgmethod
 (physics-intersect-ray-result-3d+get-collider-shape :class
  'physics-intersect-ray-result-3d :bind "get_collider_shape" :hash 3905245786)
 int)

(defgmethod
 (physics-intersect-ray-result-3d+get-collider-face-index :class
  'physics-intersect-ray-result-3d :bind "get_collider_face_index" :hash
  3905245786)
 int)