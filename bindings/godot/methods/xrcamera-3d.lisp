(common-lisp:in-package :%godot)


(defgmethod
 (xrcamera-3d+set-tracker :class 'xrcamera-3d :bind "set_tracker" :hash
  3304788590)
 :void (tracker-name string-name))

(defgmethod
 (xrcamera-3d+get-tracker :class 'xrcamera-3d :bind "get_tracker" :hash
  2002593661)
 string-name)