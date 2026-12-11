(common-lisp:in-package :%godot)


(defgproperty fuzzy-search+start-offset 'fuzzy-search :get
 'fuzzy-search+get-start-offset :set 'fuzzy-search+set-start-offset)

(defgproperty fuzzy-search+max-results 'fuzzy-search :get
 'fuzzy-search+get-max-results :set 'fuzzy-search+set-max-results)

(defgproperty fuzzy-search+max-misses 'fuzzy-search :get
 'fuzzy-search+get-max-misses :set 'fuzzy-search+set-max-misses)

(defgproperty fuzzy-search+use-exact-tokens 'fuzzy-search :get
 'fuzzy-search+get-use-exact-tokens :set 'fuzzy-search+set-use-exact-tokens)

(defgproperty fuzzy-search+case-sensitive 'fuzzy-search :get
 'fuzzy-search+get-case-sensitive :set 'fuzzy-search+set-case-sensitive)

(defgproperty fuzzy-search+filter-low-scores 'fuzzy-search :get
 'fuzzy-search+get-filter-low-scores :set 'fuzzy-search+set-filter-low-scores)

(defgproperty fuzzy-search+filter-factor 'fuzzy-search :get
 'fuzzy-search+get-filter-factor :set 'fuzzy-search+set-filter-factor)

(defgproperty fuzzy-search+filter-cutoff 'fuzzy-search :get
 'fuzzy-search+get-filter-cutoff :set 'fuzzy-search+set-filter-cutoff)