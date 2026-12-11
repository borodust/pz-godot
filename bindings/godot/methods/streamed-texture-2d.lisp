(common-lisp:in-package :%godot)


(defgmethod
 (streamed-texture-2d+load :class 'streamed-texture-2d :bind "load" :hash
  166001499)
 error (path string))

(defgmethod
 (streamed-texture-2d+get-load-path :class 'streamed-texture-2d :bind
  "get_load_path" :hash 201670096)
 string)

(defgmethod
 (streamed-texture-2d+set-max-lod-override :class 'streamed-texture-2d :bind
  "set_max_lod_override" :hash 1286410249)
 :void (max-lod int))

(defgmethod
 (streamed-texture-2d+get-max-lod-override :class 'streamed-texture-2d :bind
  "get_max_lod_override" :hash 3905245786)
 int)

(defgmethod
 (streamed-texture-2d+set-min-lod-override :class 'streamed-texture-2d :bind
  "set_min_lod_override" :hash 1286410249)
 :void (min-lod int))

(defgmethod
 (streamed-texture-2d+get-min-lod-override :class 'streamed-texture-2d :bind
  "get_min_lod_override" :hash 3905245786)
 int)