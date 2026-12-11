(common-lisp:in-package :%godot)


(defgmethod
 (texture-streaming+get-min-lod-override :class 'texture-streaming :bind
  "get_min_lod_override" :hash 3905245786)
 int)

(defgmethod
 (texture-streaming+set-min-lod-override :class 'texture-streaming :bind
  "set_min_lod_override" :hash 1286410249)
 :void (min-lod int))

(defgmethod
 (texture-streaming+get-max-lod-override :class 'texture-streaming :bind
  "get_max_lod_override" :hash 3905245786)
 int)

(defgmethod
 (texture-streaming+set-max-lod-override :class 'texture-streaming :bind
  "set_max_lod_override" :hash 1286410249)
 :void (max-lod int))

(defgmethod
 (texture-streaming+get-memory-budget-mb-override :class 'texture-streaming
  :bind "get_memory_budget_mb_override" :hash 3905245786)
 int)

(defgmethod
 (texture-streaming+set-memory-budget-mb-override :class 'texture-streaming
  :bind "set_memory_budget_mb_override" :hash 1286410249)
 :void (mb int))

(defgmethod
 (texture-streaming+get-memory-budget-bytes-used :class 'texture-streaming
  :bind "get_memory_budget_bytes_used" :hash 2455072627)
 int)

(defgmethod
 (texture-streaming+flush-texture-streaming :class 'texture-streaming :bind
  "flush_texture_streaming" :hash 3218959716)
 :void)