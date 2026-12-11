(common-lisp:in-package :%godot)


(defgmethod
 (generic-6dofjoint-3d+set-param-x :class 'generic-6dofjoint-3d :bind
  "set_param_x" :hash 2018184242)
 :void (param generic-6dofjoint-3d+param) (value float))

(defgmethod
 (generic-6dofjoint-3d+get-param-x :class 'generic-6dofjoint-3d :bind
  "get_param_x" :hash 2599835054)
 float (param generic-6dofjoint-3d+param))

(defgmethod
 (generic-6dofjoint-3d+set-param-y :class 'generic-6dofjoint-3d :bind
  "set_param_y" :hash 2018184242)
 :void (param generic-6dofjoint-3d+param) (value float))

(defgmethod
 (generic-6dofjoint-3d+get-param-y :class 'generic-6dofjoint-3d :bind
  "get_param_y" :hash 2599835054)
 float (param generic-6dofjoint-3d+param))

(defgmethod
 (generic-6dofjoint-3d+set-param-z :class 'generic-6dofjoint-3d :bind
  "set_param_z" :hash 2018184242)
 :void (param generic-6dofjoint-3d+param) (value float))

(defgmethod
 (generic-6dofjoint-3d+get-param-z :class 'generic-6dofjoint-3d :bind
  "get_param_z" :hash 2599835054)
 float (param generic-6dofjoint-3d+param))

(defgmethod
 (generic-6dofjoint-3d+set-flag-x :class 'generic-6dofjoint-3d :bind
  "set_flag_x" :hash 2451594564)
 :void (flag generic-6dofjoint-3d+flag) (value bool))

(defgmethod
 (generic-6dofjoint-3d+get-flag-x :class 'generic-6dofjoint-3d :bind
  "get_flag_x" :hash 2122427807)
 bool (flag generic-6dofjoint-3d+flag))

(defgmethod
 (generic-6dofjoint-3d+set-flag-y :class 'generic-6dofjoint-3d :bind
  "set_flag_y" :hash 2451594564)
 :void (flag generic-6dofjoint-3d+flag) (value bool))

(defgmethod
 (generic-6dofjoint-3d+get-flag-y :class 'generic-6dofjoint-3d :bind
  "get_flag_y" :hash 2122427807)
 bool (flag generic-6dofjoint-3d+flag))

(defgmethod
 (generic-6dofjoint-3d+set-flag-z :class 'generic-6dofjoint-3d :bind
  "set_flag_z" :hash 2451594564)
 :void (flag generic-6dofjoint-3d+flag) (value bool))

(defgmethod
 (generic-6dofjoint-3d+get-flag-z :class 'generic-6dofjoint-3d :bind
  "get_flag_z" :hash 2122427807)
 bool (flag generic-6dofjoint-3d+flag))

(defgmethod
 (generic-6dofjoint-3d+set-angular-target-rotation :class 'generic-6dofjoint-3d
  :bind "set_angular_target_rotation" :hash 1727505552)
 :void (target-rotation quaternion))

(defgmethod
 (generic-6dofjoint-3d+get-angular-target-rotation :class 'generic-6dofjoint-3d
  :bind "get_angular_target_rotation" :hash 1222331677)
 quaternion)

(defgmethod
 (generic-6dofjoint-3d+has-target-rotation :class 'generic-6dofjoint-3d :bind
  "has_target_rotation" :hash 36873697)
 bool)

(defgmethod
 (generic-6dofjoint-3d+clear-angular-target-rotation :class
  'generic-6dofjoint-3d :bind "clear_angular_target_rotation" :hash 3218959716)
 :void)