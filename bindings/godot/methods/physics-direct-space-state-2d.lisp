(common-lisp:in-package :%godot)


(defgmethod
 (physics-direct-space-state-2d+intersect-ray :class
  'physics-direct-space-state-2d :bind "intersect_ray" :hash 1590275562)
 dictionary (parameters physics-ray-query-parameters-2d))

(defgmethod
 (physics-direct-space-state-2d+intersect-point :class
  'physics-direct-space-state-2d :bind "intersect_point" :hash 2118456068)
 array (parameters physics-point-query-parameters-2d) (max-results int))

(defgmethod
 (physics-direct-space-state-2d+intersect-shape :class
  'physics-direct-space-state-2d :bind "intersect_shape" :hash 2488867228)
 array (parameters physics-shape-query-parameters-2d) (max-results int))

(defgmethod
 (physics-direct-space-state-2d+cast-motion :class
  'physics-direct-space-state-2d :bind "cast_motion" :hash 711275086)
 packed-float-32array (parameters physics-shape-query-parameters-2d))

(defgmethod
 (physics-direct-space-state-2d+collide-shape :class
  'physics-direct-space-state-2d :bind "collide_shape" :hash 2488867228)
 array (parameters physics-shape-query-parameters-2d) (max-results int))

(defgmethod
 (physics-direct-space-state-2d+get-rest-info :class
  'physics-direct-space-state-2d :bind "get_rest_info" :hash 2803666496)
 dictionary (parameters physics-shape-query-parameters-2d))

(defgmethod
 (physics-direct-space-state-2d+intersect-ray-into :class
  'physics-direct-space-state-2d :bind "intersect_ray_into" :hash 2480877099)
 bool (parameters physics-ray-query-parameters-2d)
 (result physics-intersect-ray-result-2d))

(defgmethod
 (physics-direct-space-state-2d+intersect-point-into :class
  'physics-direct-space-state-2d :bind "intersect_point_into" :hash 2338147429)
 bool (parameters physics-point-query-parameters-2d)
 (result physics-intersect-point-result-2d))

(defgmethod
 (physics-direct-space-state-2d+intersect-shape-into :class
  'physics-direct-space-state-2d :bind "intersect_shape_into" :hash 1052395953)
 bool (parameters physics-shape-query-parameters-2d)
 (result physics-intersect-shape-result-2d))

(defgmethod
 (physics-direct-space-state-2d+cast-motion-into :class
  'physics-direct-space-state-2d :bind "cast_motion_into" :hash 1136743640)
 bool (parameters physics-shape-query-parameters-2d)
 (result physics-cast-motion-result-2d))

(defgmethod
 (physics-direct-space-state-2d+collide-shape-into :class
  'physics-direct-space-state-2d :bind "collide_shape_into" :hash 2406737026)
 bool (parameters physics-shape-query-parameters-2d)
 (result physics-collide-shape-result-2d))

(defgmethod
 (physics-direct-space-state-2d+get-rest-info-into :class
  'physics-direct-space-state-2d :bind "get_rest_info_into" :hash 328042613)
 bool (parameters physics-shape-query-parameters-2d)
 (result physics-get-rest-info-result-2d))