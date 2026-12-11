(common-lisp:in-package :%godot)


(defgproperty fuzzy-search-match+target 'fuzzy-search-match :get
 'fuzzy-search-match+get-target :set 'fuzzy-search-match+set-target)

(defgproperty fuzzy-search-match+score 'fuzzy-search-match :get
 'fuzzy-search-match+get-score :set 'fuzzy-search-match+set-score)

(defgproperty fuzzy-search-match+original-index 'fuzzy-search-match :get
 'fuzzy-search-match+get-original-index :set
 'fuzzy-search-match+set-original-index)