(common-lisp:in-package :%godot)


(defgproperty streamed-texture-2d+load-path 'streamed-texture-2d :get
 'streamed-texture-2d+get-load-path :set 'streamed-texture-2d+load)

(defgproperty streamed-texture-2d+max-lod-override 'streamed-texture-2d :get
 'streamed-texture-2d+get-max-lod-override :set
 'streamed-texture-2d+set-max-lod-override)

(defgproperty streamed-texture-2d+min-lod-override 'streamed-texture-2d :get
 'streamed-texture-2d+get-min-lod-override :set
 'streamed-texture-2d+set-min-lod-override)