(common-lisp:in-package :%godot)


(defgmethod
 (bone-space-adjuster-3d+set-use-bone-skin-scale-for-all-bones :class
  'bone-space-adjuster-3d :bind "set_use_bone_skin_scale_for_all_bones" :hash
  2586408642)
 :void (enabled bool))

(defgmethod
 (bone-space-adjuster-3d+are-all-bones-using-bone-skin-scale :class
  'bone-space-adjuster-3d :bind "are_all_bones_using_bone_skin_scale" :hash
  36873697)
 bool)

(defgmethod
 (bone-space-adjuster-3d+set-bone-name :class 'bone-space-adjuster-3d :bind
  "set_bone_name" :hash 3780747571)
 :void (index int) (bone-name string-name))

(defgmethod
 (bone-space-adjuster-3d+get-bone-name :class 'bone-space-adjuster-3d :bind
  "get_bone_name" :hash 659327637)
 string-name (index int))

(defgmethod
 (bone-space-adjuster-3d+set-bone :class 'bone-space-adjuster-3d :bind
  "set_bone" :hash 3937882851)
 :void (index int) (bone int))

(defgmethod
 (bone-space-adjuster-3d+get-bone :class 'bone-space-adjuster-3d :bind
  "get_bone" :hash 923996154)
 int (index int))

(defgmethod
 (bone-space-adjuster-3d+set-use-bone-skin-scale :class 'bone-space-adjuster-3d
  :bind "set_use_bone_skin_scale" :hash 300928843)
 :void (index int) (enabled bool))

(defgmethod
 (bone-space-adjuster-3d+is-using-bone-skin-scale :class
  'bone-space-adjuster-3d :bind "is_using_bone_skin_scale" :hash 1116898809)
 bool (index int))

(defgmethod
 (bone-space-adjuster-3d+set-bone-scale :class 'bone-space-adjuster-3d :bind
  "set_bone_scale" :hash 1530502735)
 :void (index int) (scale vector-3))

(defgmethod
 (bone-space-adjuster-3d+get-bone-scale :class 'bone-space-adjuster-3d :bind
  "get_bone_scale" :hash 711720468)
 vector-3 (index int))

(defgmethod
 (bone-space-adjuster-3d+set-setting-size :class 'bone-space-adjuster-3d :bind
  "set_setting_size" :hash 1286410249)
 :void (size int))

(defgmethod
 (bone-space-adjuster-3d+get-setting-size :class 'bone-space-adjuster-3d :bind
  "get_setting_size" :hash 2455072627)
 int)

(defgmethod
 (bone-space-adjuster-3d+clear-setting :class 'bone-space-adjuster-3d :bind
  "clear_setting" :hash 3218959716)
 :void)