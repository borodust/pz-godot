(common-lisp:in-package :%godot)


(defgmethod
 (open-xrspatial-container-extension+is-enabled :class
  'open-xrspatial-container-extension :bind "is_enabled" :hash 36873697)
 bool)

(defgmethod
 (open-xrspatial-container-extension+is-spatial-container-active :class
  'open-xrspatial-container-extension :bind "is_spatial_container_active" :hash
  36873697)
 bool)

(defgmethod
 (open-xrspatial-container-extension+get-supported-bounds-modes :class
  'open-xrspatial-container-extension :bind "get_supported_bounds_modes" :hash
  2915620761)
 array)

(defgmethod
 (open-xrspatial-container-extension+get-spatial-container-state :class
  'open-xrspatial-container-extension :bind "get_spatial_container_state" :hash
  212870561)
 open-xrspatial-container-state)

(defgmethod
 (open-xrspatial-container-extension+get-spatial-container-bounds :class
  'open-xrspatial-container-extension :bind "get_spatial_container_bounds"
  :hash 3783033775)
 vector-3)

(defgmethod
 (open-xrspatial-container-extension+request-spatial-container-bounds-mode
  :class 'open-xrspatial-container-extension :bind
  "request_spatial_container_bounds_mode" :hash 1261129373)
 bool (bounds-mode open-xrspatial-container-state+bounds-mode))

(defgmethod
 (open-xrspatial-container-extension+request-spatial-container-visible :class
  'open-xrspatial-container-extension :bind "request_spatial_container_visible"
  :hash 2703660260)
 bool (visible bool))