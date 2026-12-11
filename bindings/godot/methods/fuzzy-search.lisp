(common-lisp:in-package :%godot)


(defgmethod
 (fuzzy-search+set-start-offset :class 'fuzzy-search :bind "set_start_offset"
  :hash 1286410249)
 :void (start-offset int))

(defgmethod
 (fuzzy-search+get-start-offset :class 'fuzzy-search :bind "get_start_offset"
  :hash 3905245786)
 int)

(defgmethod
 (fuzzy-search+set-max-results :class 'fuzzy-search :bind "set_max_results"
  :hash 1286410249)
 :void (max-results int))

(defgmethod
 (fuzzy-search+get-max-results :class 'fuzzy-search :bind "get_max_results"
  :hash 3905245786)
 int)

(defgmethod
 (fuzzy-search+set-max-misses :class 'fuzzy-search :bind "set_max_misses" :hash
  1286410249)
 :void (max-misses int))

(defgmethod
 (fuzzy-search+get-max-misses :class 'fuzzy-search :bind "get_max_misses" :hash
  3905245786)
 int)

(defgmethod
 (fuzzy-search+set-use-exact-tokens :class 'fuzzy-search :bind
  "set_use_exact_tokens" :hash 2586408642)
 :void (use-exact-tokens bool))

(defgmethod
 (fuzzy-search+get-use-exact-tokens :class 'fuzzy-search :bind
  "get_use_exact_tokens" :hash 36873697)
 bool)

(defgmethod
 (fuzzy-search+set-case-sensitive :class 'fuzzy-search :bind
  "set_case_sensitive" :hash 2586408642)
 :void (case-sensitive bool))

(defgmethod
 (fuzzy-search+get-case-sensitive :class 'fuzzy-search :bind
  "get_case_sensitive" :hash 36873697)
 bool)

(defgmethod
 (fuzzy-search+set-filter-low-scores :class 'fuzzy-search :bind
  "set_filter_low_scores" :hash 2586408642)
 :void (filter-low-scores bool))

(defgmethod
 (fuzzy-search+get-filter-low-scores :class 'fuzzy-search :bind
  "get_filter_low_scores" :hash 36873697)
 bool)

(defgmethod
 (fuzzy-search+set-filter-factor :class 'fuzzy-search :bind "set_filter_factor"
  :hash 373806689)
 :void (filter-factor float))

(defgmethod
 (fuzzy-search+get-filter-factor :class 'fuzzy-search :bind "get_filter_factor"
  :hash 1740695150)
 float)

(defgmethod
 (fuzzy-search+set-filter-cutoff :class 'fuzzy-search :bind "set_filter_cutoff"
  :hash 373806689)
 :void (filter-cutoff float))

(defgmethod
 (fuzzy-search+get-filter-cutoff :class 'fuzzy-search :bind "get_filter_cutoff"
  :hash 1740695150)
 float)

(defgmethod
 (fuzzy-search+search :class 'fuzzy-search :bind "search" :hash 1830672150)
 fuzzy-search-match (query string) (target string))

(defgmethod
 (fuzzy-search+search-all :class 'fuzzy-search :bind "search_all" :hash
  4033994781)
 array (query string) (targets packed-string-array))