(common-lisp:in-package :%godot)


(defgmethod
 (fuzzy-search-match+set-target :class 'fuzzy-search-match :bind "set_target"
  :hash 83702148)
 :void (target string))

(defgmethod
 (fuzzy-search-match+get-target :class 'fuzzy-search-match :bind "get_target"
  :hash 201670096)
 string)

(defgmethod
 (fuzzy-search-match+set-score :class 'fuzzy-search-match :bind "set_score"
  :hash 1286410249)
 :void (score int))

(defgmethod
 (fuzzy-search-match+get-score :class 'fuzzy-search-match :bind "get_score"
  :hash 3905245786)
 int)

(defgmethod
 (fuzzy-search-match+set-original-index :class 'fuzzy-search-match :bind
  "set_original_index" :hash 1286410249)
 :void (original-index int))

(defgmethod
 (fuzzy-search-match+get-original-index :class 'fuzzy-search-match :bind
  "get_original_index" :hash 3905245786)
 int)

(defgmethod
 (fuzzy-search-match+get-matched-substrings :class 'fuzzy-search-match :bind
  "get_matched_substrings" :hash 3995934104)
 array)