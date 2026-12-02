# Struct

A derived type definition.

## Declaration

### Syntax

```text
Struct(symbol_table symtab, identifier name, ttype struct_signature,
    identifier* dependencies, identifier* members,
    identifier* member_functions, abi abi, access access,
    bool is_packed, bool is_abstract, bool is_sequence,
    call_arg* initializers, expr? alignment, symbol? parent,
    identifier* kind_params, identifier* type_params,
    len_member* len_members, symbol? kind_template)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `symtab` | the symbol table of the type: one [Variable](Variable.md) per data component and one [StructMethodDeclaration](StructMethodDeclaration.md) per type-bound procedure. |
| `name` | the name of the derived type. |
| `struct_signature` | the [StructType](../type_nodes/StructType.md) that describes an instance of this type, with `is_cstruct` true (`asr.verify.struct.signature_is_instance_type`). |
| `dependencies` | the names of the symbols the definition refers to. |
| `members` | the names of the data components, in declaration order. The order fixes the storage layout. |
| `member_functions` | the names of the type-bound procedures. |
| `abi` | `Source` for a type defined here, `BindC` for `bind(c)`. |
| `access` | `Public` or `Private`. |
| `is_packed` | `true` when the layout must not be padded. |
| `is_abstract` | `true` for an `abstract` type, which cannot be instantiated. |
| `is_sequence` | `true` for a `sequence` type, whose components are laid out in declaration order with no padding. |
| `initializers` | the default initializers of the components, in `members` order. |
| `alignment` | an explicit alignment in bytes, or `nil`. |
| `parent` | the type this one extends, or `nil`. |
| `kind_params` | the names of the kind type parameters of the type. |
| `type_params` | the names of all type parameters, kind and length, of the type's own derived-type-stmt, in the order it lists them; the parameters of a parent type are not repeated. Empty for a type without length type parameters. |
| `len_members` | one [len_member](../helper_nodes/len_member.md) for each component whose declared type depends on a length type parameter. |
| `kind_template` | for a specialization of a type with kind type parameters, the type it was made from (whose own `kind_template` is `nil`); `nil` otherwise. |

### Return values

None.

## Description

**Struct** is the definition of a derived type, and it is a symbol: it is
owned by a symbol table and referred to by name. The type of a *variable* of
that type is the separate [StructType](../type_nodes/StructType.md), which
holds the component types.

`members` is authoritative for layout. The symbol table is a mapping and says
nothing about order, so a backend that walks components must walk `members` and
look each name up, never iterate the symbol table.

A length type parameter is a data component of its own: an integer
[Variable](Variable.md) of `Default` storage, listed in `members` and in
`type_params`, whose `symbolic_value` is the default value, if there is one.
Every object holds the values of its length type parameters. A kind type
parameter is a `Parameter` [Variable](Variable.md) instead, whose value is
known at compile time. The components whose sizes depend on the length type
parameters are listed in `len_members`, and their member Variables have an
allocatable storage type (see [len_member](../helper_nodes/len_member.md)).
The values of the length type parameters of a declared entity are the
`len_values` of its [StructType](../type_nodes/StructType.md).

Kind type parameters are not represented in the types of entities: the
frontend makes a separate Struct for each combination of kind type parameter
values a type is used with, its specialization, whose `kind_params` are empty
and whose Variables of the kind type parameters have the values. Its
`kind_template` is the type it was made from, in the same symbol table, so
that SAME_TYPE_AS and EXTENDS_TYPE_OF, which do not consider kind type
parameters, can treat all the specializations of a type as one type.

A component is read with
[StructInstanceMember](../expression_nodes/StructInstanceMember.md) and a whole
value is built with
[StructConstructor](../expression_nodes/StructConstructor.md).

## Examples

An ASR text document that uses it:

```{literalinclude} ../../examples/struct.asr
:language: clojure
```

A type with length type parameters:

```{literalinclude} ../../examples/struct_len_params.asr
:language: clojure
```

## See Also

[len_member](../helper_nodes/len_member.md), [type_param_value](../helper_nodes/type_param_value.md), [StructType](../type_nodes/StructType.md), [StructInstanceMember](../expression_nodes/StructInstanceMember.md), [StructConstructor](../expression_nodes/StructConstructor.md), [StructMethodDeclaration](StructMethodDeclaration.md), [Union](Union.md)
