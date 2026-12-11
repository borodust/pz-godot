(common-lisp:in-package :%godot)


(defgmethod
 (scene-paint-2deditor+register-scene-provider :class 'scene-paint-2deditor
  :bind "register_scene_provider" :hash 2575427985)
 :void (control control) (callback callable))

(defgmethod
 (scene-paint-2deditor+unregister-scene-provider :class 'scene-paint-2deditor
  :bind "unregister_scene_provider" :hash 1496901182)
 :void (control control))

(defgmethod
 (scene-paint-2deditor+set-painted-scene :class 'scene-paint-2deditor :bind
  "set_painted_scene" :hash 2735608809)
 :void (scene node-2d))

(defgmethod
 (scene-paint-2deditor+get-painted-scene :class 'scene-paint-2deditor :bind
  "get_painted_scene" :hash 3536679914)
 node-2d)