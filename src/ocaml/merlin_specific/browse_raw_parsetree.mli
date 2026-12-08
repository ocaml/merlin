(** Parsetree versions of {!Browse_raw}, see its doc. *)

open Parsetree

type node =
  | Dummy
  | Expression of expression
  | Pattern of pattern
  | Case of case
  | Class_expr of class_expr
  | Class_structure of class_structure
  | Class_field of class_field
  | Class_field_kind of class_field_kind
  | Module_expr of module_expr
  | Structure of structure
  | Signature of signature
  | Structure_item of structure_item
  | Signature_item of signature_item
  | Module_binding of module_binding
  | Value_binding of value_binding
  | Module_type of module_type
  | Module_declaration of module_declaration
  | Module_type_declaration of module_type_declaration
  | With_constraint of with_constraint
  | Core_type of core_type
  | Package_type of package_type
  | Row_field of row_field
  | Value_description of value_description
  | Type_declaration of type_declaration
  | Type_extension of type_extension
  | Extension_constructor of extension_constructor
  | Label_declaration of label_declaration
  | Constructor_declaration of constructor_declaration
  | Class_type of class_type
  | Class_signature of class_signature
  | Class_type_field of class_type_field
  | Class_declaration of class_declaration
  | Class_description of class_description
  | Class_type_declaration of class_type_declaration
  | Binding_op of binding_op
  | Include_description of include_description
  | Include_declaration of include_declaration
  | Open_description of open_description
  | Open_declaration of open_declaration
  | Method_call of expression * string Location.loc
  | Record_field of
      [ `Expression of expression | `Pattern of pattern ]
      * Longident.t Location.loc
  | Module_binding_name of module_binding
  | Module_declaration_name of module_declaration
  | Module_type_declaration_name of module_type_declaration
  | Class_declaration_name of class_declaration
  | Class_type_declaration_name of class_type_declaration
  | Class_description_name of class_description
  | Class_field_name of class_field
  | Exp_new_class_name of Longident.t Location.loc
  | Extension of extension
  | Constraint of expression * type_constraint * Warnings.loc
  | Hole of Warnings.loc

val fold_node : (node -> 'a -> 'a) -> node -> 'a -> 'a
val node_attributes : node -> attributes
val has_attr : name:string -> node -> bool
val node_real_loc : Location.t -> node -> Location.t
val node_merlin_loc : Warnings.loc -> node -> Warnings.loc
