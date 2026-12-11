(common-lisp:in-package :%godot)


(defgmethod
 (visual-shader-group+set-group-name :class 'visual-shader-group :bind
  "set_group_name" :hash 83702148)
 :void (name string))

(defgmethod
 (visual-shader-group+get-group-name :class 'visual-shader-group :bind
  "get_group_name" :hash 201670096)
 string)

(defgmethod
 (visual-shader-group+insert-input-port :class 'visual-shader-group :bind
  "insert_input_port" :hash 3880595796)
 string (id int) (type visual-shader-node+port-type) (name string))

(defgmethod
 (visual-shader-group+remove-input-port :class 'visual-shader-group :bind
  "remove_input_port" :hash 1286410249)
 :void (id int))

(defgmethod
 (visual-shader-group+move-input-port :class 'visual-shader-group :bind
  "move_input_port" :hash 3937882851)
 :void (from int) (to int))

(defgmethod
 (visual-shader-group+set-input-port-name :class 'visual-shader-group :bind
  "set_input_port_name" :hash 501894301)
 :void (id int) (name string))

(defgmethod
 (visual-shader-group+set-input-port-type :class 'visual-shader-group :bind
  "set_input_port_type" :hash 1959648900)
 :void (id int) (type visual-shader-node+port-type))

(defgmethod
 (visual-shader-group+set-input-port-count :class 'visual-shader-group :bind
  "set_input_port_count" :hash 1286410249)
 :void (count int))

(defgmethod
 (visual-shader-group+get-input-port-count :class 'visual-shader-group :bind
  "get_input_port_count" :hash 3905245786)
 int)

(defgmethod
 (visual-shader-group+get-input-port-name :class 'visual-shader-group :bind
  "get_input_port_name" :hash 844755477)
 string (id int))

(defgmethod
 (visual-shader-group+get-input-port-type :class 'visual-shader-group :bind
  "get_input_port_type" :hash 4102573379)
 visual-shader-node+port-type (id int))

(defgmethod
 (visual-shader-group+insert-output-port :class 'visual-shader-group :bind
  "insert_output_port" :hash 3880595796)
 string (id int) (type visual-shader-node+port-type) (name string))

(defgmethod
 (visual-shader-group+remove-output-port :class 'visual-shader-group :bind
  "remove_output_port" :hash 1286410249)
 :void (id int))

(defgmethod
 (visual-shader-group+move-output-port :class 'visual-shader-group :bind
  "move_output_port" :hash 3937882851)
 :void (from int) (to int))

(defgmethod
 (visual-shader-group+set-output-port-name :class 'visual-shader-group :bind
  "set_output_port_name" :hash 501894301)
 :void (id int) (name string))

(defgmethod
 (visual-shader-group+set-output-port-type :class 'visual-shader-group :bind
  "set_output_port_type" :hash 1959648900)
 :void (id int) (type visual-shader-node+port-type))

(defgmethod
 (visual-shader-group+set-output-port-count :class 'visual-shader-group :bind
  "set_output_port_count" :hash 1286410249)
 :void (count int))

(defgmethod
 (visual-shader-group+get-output-port-count :class 'visual-shader-group :bind
  "get_output_port_count" :hash 3905245786)
 int)

(defgmethod
 (visual-shader-group+get-output-port-name :class 'visual-shader-group :bind
  "get_output_port_name" :hash 844755477)
 string (id int))

(defgmethod
 (visual-shader-group+get-output-port-type :class 'visual-shader-group :bind
  "get_output_port_type" :hash 4102573379)
 visual-shader-node+port-type (id int))

(defgmethod
 (visual-shader-group+add-node :class 'visual-shader-group :bind "add_node"
  :hash 3625527446)
 :void (node visual-shader-node) (position vector-2) (id int))

(defgmethod
 (visual-shader-group+get-node :class 'visual-shader-group :bind "get_node"
  :hash 1177927464)
 visual-shader-node (id int))

(defgmethod
 (visual-shader-group+set-node-position :class 'visual-shader-group :bind
  "set_node_position" :hash 163021252)
 :void (id int) (position vector-2))

(defgmethod
 (visual-shader-group+get-node-position :class 'visual-shader-group :bind
  "get_node_position" :hash 2299179447)
 vector-2 (id int))

(defgmethod
 (visual-shader-group+get-node-list :class 'visual-shader-group :bind
  "get_node_list" :hash 1930428628)
 packed-int-32array)

(defgmethod
 (visual-shader-group+get-valid-node-id :class 'visual-shader-group :bind
  "get_valid_node_id" :hash 3905245786)
 int)

(defgmethod
 (visual-shader-group+remove-node :class 'visual-shader-group :bind
  "remove_node" :hash 1286410249)
 :void (id int))

(defgmethod
 (visual-shader-group+replace-node :class 'visual-shader-group :bind
  "replace_node" :hash 3780747571)
 :void (id int) (new-class string-name))

(defgmethod
 (visual-shader-group+is-node-connection :class 'visual-shader-group :bind
  "is_node_connection" :hash 1701679529)
 bool (from-node int) (from-port int) (to-node int) (to-port int))

(defgmethod
 (visual-shader-group+can-connect-nodes :class 'visual-shader-group :bind
  "can_connect_nodes" :hash 1701679529)
 bool (from-node int) (from-port int) (to-node int) (to-port int))

(defgmethod
 (visual-shader-group+connect-nodes :class 'visual-shader-group :bind
  "connect_nodes" :hash 3684568301)
 error (from-node int) (from-port int) (to-node int) (to-port int))

(defgmethod
 (visual-shader-group+disconnect-nodes :class 'visual-shader-group :bind
  "disconnect_nodes" :hash 4275841770)
 :void (from-node int) (from-port int) (to-node int) (to-port int))

(defgmethod
 (visual-shader-group+connect-nodes-forced :class 'visual-shader-group :bind
  "connect_nodes_forced" :hash 4275841770)
 :void (from-node int) (from-port int) (to-node int) (to-port int))

(defgmethod
 (visual-shader-group+get-node-connections :class 'visual-shader-group :bind
  "get_node_connections" :hash 3995934104)
 array)

(defgmethod
 (visual-shader-group+attach-node-to-frame :class 'visual-shader-group :bind
  "attach_node_to_frame" :hash 3937882851)
 :void (id int) (frame int))

(defgmethod
 (visual-shader-group+detach-node-from-frame :class 'visual-shader-group :bind
  "detach_node_from_frame" :hash 1286410249)
 :void (id int))