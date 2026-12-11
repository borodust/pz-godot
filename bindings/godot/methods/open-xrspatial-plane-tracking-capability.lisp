(common-lisp:in-package :%godot)


(defgmethod
 (open-xrspatial-plane-tracking-capability+is-supported :class
  'open-xrspatial-plane-tracking-capability :bind "is_supported" :hash
  2240911060)
 bool)

(defgmethod
 (open-xrspatial-plane-tracking-capability+start-entity-discovery :class
  'open-xrspatial-plane-tracking-capability :bind "start_entity_discovery"
  :hash 3452714169)
 open-xrfuture-result (spatial-context rid) (component-data array)
 (next-snapshot-create open-xrstructure-base)
 (next-snapshot-query open-xrstructure-base) (user-callback callable))

(defgmethod
 (open-xrspatial-plane-tracking-capability+get-built-in-tracking-state :class
  'open-xrspatial-plane-tracking-capability :bind "get_built_in_tracking_state"
  :hash 434811308)
 open-xrspatial-entity-extension+tracking-state)

(defgmethod
 (open-xrspatial-plane-tracking-capability+start-built-in-tracking :class
  'open-xrspatial-plane-tracking-capability :bind "start_built_in_tracking"
  :hash 2240911060)
 bool)

(defgmethod
 (open-xrspatial-plane-tracking-capability+stop-built-in-tracking :class
  'open-xrspatial-plane-tracking-capability :bind "stop_built_in_tracking"
  :hash 3216645846)
 :void (clear-trackers bool))