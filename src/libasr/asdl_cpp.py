"""
Generate C++ AST node definitions from an ASDL description.
"""

import os
from pathlib import Path
import sys

import asdl


class ASDLVisitor(asdl.VisitorBase):

    def __init__(self, stream, data):
        super(ASDLVisitor, self).__init__()
        self.stream = stream
        self.data = data

    def visitModule(self, mod, *args):
        for df in mod.dfns:
            self.visit(df, *args)

    def visitSum(self, sum, *args):
        for tp in sum.types:
            self.visit(tp, *args)

    def visitType(self, tp, *args):
        self.visit(tp.value, *args)

    def visitProduct(self, prod, *args):
        for field in prod.fields:
            self.visit(field, *args)

    def visitConstructor(self, cons, *args):
        for field in cons.fields:
            self.visit(field, *args)

    def visitField(self, field, *args):
        pass

    def emit(self, line, level=0):
        indent = "    "*level
        self.stream.write(indent + line + "\n")


def is_simple_sum(sum):
    """
    Returns true if `sum` is a simple sum.

    Example of a simple sum:

        boolop = And | Or

    Example of not a simple sum:

        type
            = Integer(int kind)
            | Real(int kind)

    """
    assert isinstance(sum, asdl.Sum)
    for constructor in sum.types:
        if constructor.fields:
            return False
    return True

def attr_to_args(attrs):
    args = []
    for attr in attrs:
        kw = ""
        if attr.type == "int":
            if attr.name in ["lineno", "col_offset"]:
                kw = "=1"
            else:
                kw = "=0"
        elif attr.type in ["string", "identifier"]:
            kw = '=None'
        elif attr.seq:
            kw = "=[]"
        else:
            kw = "=None"
        args.append(attr.name + kw)
    return ", ".join(args)

simple_sums = []
sums = []
products = []
subs = {}

def convert_type(asdl_type, seq, opt, mod_name):
    if asdl_type in simple_sums:
        type_ = asdl_type + "Type"
        assert not seq
    elif asdl_type == "string":
        type_ = "char*"
        assert not seq
    elif asdl_type == "identifier":
        type_ = "char*"
        if seq:
            # List of strings is **
            type_ = type_ + "*"
    elif asdl_type == "bool":
        type_ = "bool"
        assert not seq
    elif asdl_type == "float":
        type_ = "double"
        assert not seq
    elif asdl_type == "node":
        type_ = "%s_t*" % mod_name
        if seq:
            type_ = type_ + "*"
    elif asdl_type == "symbol_table":
        type_ = "SymbolTable*"
    elif asdl_type == "int":
        type_ = "int64_t"
        assert not seq
    elif asdl_type == "void":
        type_ = "void *"
        assert not seq
    elif asdl_type == "location":
        type_ = "Location*"
        assert not seq
    else:
        type_ = asdl_type + "_t"
        if asdl_type in products:
            # Product type
            # Not a pointer by default
            if seq or opt:
                # Sequence or an optional argument must be a pointer
                type_ = type_ + "*"
        else:
            # Sum type
            # Sum type is polymorphic, must be a pointer
            type_ = type_ + "*"
            if seq:
                # Sequence of polymorphic types must be a double pointer
                type_ = type_ + "*"
    return type_

class CollectVisitor(ASDLVisitor):

    def visitType(self, tp):
        self.visit(tp.value, tp.name)

    def visitSum(self, sum, base):
        if not is_simple_sum(sum):
            sums.append(base);

class ASTNodeVisitor0(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Forward declarations")
        self.emit("")
        super(ASTNodeVisitor0, self).visitModule(mod)

    def visitType(self, tp):
        self.visit(tp.value, tp.name)

    def visitSum(self, sum, base):
        if is_simple_sum(sum):
            simple_sums.append(base)
            self.emit("enum %sType // Simple Sum" % base)
            self.emit("{ // Types");
            s = [cons.name for cons in sum.types]
            self.emit(    ", ".join(s), 1)
            self.emit("};");
        else:
            self.emit("struct %s_t; // Sum" % base)

    def visitProduct(self, product, name):
        products.append(name)
        self.emit("struct %s_t; // Product" % name)


class ASTNodeVisitor1(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Products declarations")
        self.emit("")
        self.mod = mod
        super(ASTNodeVisitor1, self).visitModule(mod)

    def visitType(self, tp):
        self.visit(tp.value, tp.name)

    def visitProduct(self, product, name):
        self.emit("struct %s_t // Product" % name)
        self.emit("{");
        self.emit(    "Location loc;", 1);
        for f in product.fields:
            type_ = convert_type(f.type, f.seq, f.opt, self.mod.name.lower())
            if f.seq:
                seq = " size_t n_%s; // Sequence" % f.name
            else:
                seq = ""
            # Many places create a product and set only some of its fields.
            # An argument is passed by reference unless told otherwise:
            # asr_verify rejects that where it is wrong, but could not tell a
            # forgotten flag from the copy that `call f((x))` asks for.
            init = ""
            if f.type == "bool":
                init = " = true" if f.name == "by_reference" else " = false"
            self.emit("%s m_%s%s;%s" % (type_, f.name, init, seq), 1)
        self.emit("};");


class ASTNodeVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Sums declarations")
        self.emit("")
        self.mod = mod
        super(ASTNodeVisitor, self).visitModule(mod)

    def visitType(self, tp):
        self.visit(tp.value, tp.name)

    def visitSum(self, sum, base):
        if not is_simple_sum(sum):
            self.emit("enum %sType // Types" % base)
            self.emit("{");
            s = [cons.name for cons in sum.types]
            self.emit(    ", ".join(s), 1)
            self.emit("};");
            self.emit("")
            self.emit("struct %s_t // Sum" % base)
            self.emit("{")
            mod = subs["mod"]
            self.emit(    "const static %sType class_type = %sType::%s;" \
                    % (mod, mod, base), 1)
            self.emit(    "%(mod)s_t base;" % subs, 1)
            self.emit(    "%sType type;" % base, 1)
            if base == "ttype":
                # Set only on nodes of the type table (asr_type_table.cpp):
                # the 1-based index of the node, and the low bits of its
                # structural hash, which asr_verify recomputes to detect a
                # node that was changed after it was interned.
                self.emit(    "uint32_t intern_id;", 1)
                self.emit(    "uint32_t intern_hash;", 1)
            self.emit("};")
            self.emit("")
            if base == "ttype":
                self.emit("// Returns the node for the type `candidate` "
                    "describes: the shared one if the")
                self.emit("// type can be interned, otherwise a new copy "
                    "(asr_type_table.cpp).")
                self.emit("ttype_t* intern_ttype(Allocator &al, "
                    "const ttype_t *candidate);")
                self.emit("// Whether `t` is a type interned in `al` and interning is not paused,")
                self.emit("// so that `t` is its own copy in `al`.")
                self.emit("bool ttype_is_own_interned(Allocator &al, const ttype_t *t);")
                self.emit("")
            for cons in sum.types:
                self.visit(cons, base, sum.attributes)
            self.emit("")
            self.emit("")

    def visitConstructor(self, cons, base, extra_attributes):
        self.emit("struct %s_t // Constructor" % cons.name, 1)
        self.emit("{", 1);
        self.emit(    "const static %sType class_type = %sType::%s;" \
                % (base, base, cons.name), 2)
        self.emit(    "typedef %s_t parent_type;" % base, 2)
        self.emit(    "%s_t base;" % base, 2);
        args = ["Allocator &al", "const Location &a_loc"]
        lines = []
        # An optional symbol reference or product that only defaulted fields
        # follow defaults to absent, so that appending one to a constructor
        # does not change its existing callers.
        defaulted = set()
        for f in reversed(cons.fields):
            if f.type == "location" or (
                    (f.type == "symbol" or f.type in products)
                    and f.opt and not f.seq):
                defaulted.add(f.name)
            else:
                break
        for f in cons.fields:
            type_ = convert_type(f.type, f.seq, f.opt, self.mod.name.lower())
            if f.seq:
                seq = " size_t n_%s; // Sequence" % f.name
            else:
                seq = ""
            self.emit("%s m_%s;%s" % (type_, f.name, seq), 2)
            if f.name in defaulted:
                args.append("%s a_%s = nullptr" % (type_, f.name))
            else:
                args.append("%s a_%s" % (type_, f.name))
            lines.append("n->m_%s = a_%s;" % (f.name, f.name))
            if f.name in ["global_scope", "symtab"]:
                lines.append("a_%s->asr_owner = (asr_t*)n;" % (f.name))
            if f.seq:
                args.append("size_t n_%s" % (f.name))
                lines.append("n->n_%s = n_%s;" % (f.name, f.name))
        self.emit("};", 1)
        if ( cons.name == "IntegerConstant" ):
            args[-1] += " = ASR::integerbozType::Decimal"
        self.emit("static inline %s_t* make_%s_t(%s) {" % (subs["mod"],
            cons.name, ", ".join(args)), 1)
        if base == "ttype":
            # Types are built on the stack and interned.
            self.emit(    "%s_t n_{};" % cons.name, 2)
            self.emit(    "%s_t *n = &n_;" % cons.name, 2)
        else:
            self.emit(    "%s_t *n;" % cons.name, 2)
            self.emit(    "n = al.make_new<%s_t>();" % cons.name, 2)
        self.emit(    "n->base.type = %sType::%s;" % (base, cons.name), 2)
        self.emit(    "n->base.base.type = %sType::%s;" % (subs["mod"],
            base), 2)
        self.emit(    "n->base.base.loc = a_loc;", 2)
        for line in lines:
            self.emit(line, 2)
        if base == "ttype":
            self.emit(    "return (%(mod)s_t*)intern_ttype(al, (ttype_t*)n);"
                % subs, 2)
        else:
            self.emit(    "return (%(mod)s_t*)n;" % subs, 2)
        self.emit("}", 1)
        self.emit("")

class ASTVisitorVisitor1(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Visitor functions")
        self.emit("")
        super(ASTVisitorVisitor1, self).visitModule(mod)

    def visitType(self, tp):
        self.visit(tp.value, tp.name)

    def visitSum(self, sum, base):
        if not is_simple_sum(sum):
            self.emit("template <class Visitor>")
            self.emit("static void visit_%s_t(const %s_t &x, Visitor &v) {" \
                    % (base, base))
            self.emit(    "LCOMPILERS_ASSERT(x.base.type == %sType::%s)" \
                    % (subs["mod"], base), 1)
            self.emit(    "switch (x.type) {", 1)
            for type_ in sum.types:
                self.emit("        case %sType::%s: { v.visit_%s((const %s_t &)x);"
                    " return; }" % (base, type_.name, type_.name, type_.name))
            self.emit("    }")
            self.emit("}")
            self.emit("")

class ASTVisitorVisitor1b(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("template <class Visitor>")
        self.emit("static void visit_%(mod)s_t(const %(mod)s_t &x, Visitor &v) {" % subs)
        self.emit("    switch (x.type) {")
        for type_ in sums:
            self.emit("        case %sType::%s: { v.visit_%s((const %s_t &)x);"
                " return; }" % (subs["mod"], type_, type_, type_))
        self.emit("    }")
        self.emit("}")
        self.emit("")

class ASTVisitorVisitor2(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Visitor base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class BaseVisitor")
        self.emit("{")
        self.emit("private:")
        self.emit("    StructType& self() { return static_cast<StructType&>(*this); }")
        self.emit("public:")
        self.emit(    "void visit_%(mod)s(const %(mod)s_t &b) { visit_%(mod)s_t(b, self()); }" % subs, 1)
        super(ASTVisitorVisitor2, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        self.visit(tp.value, tp.name)

    def visitSum(self, sum, base):
        if not is_simple_sum(sum):
            self.emit("void visit_%s(const %s_t &b) { visit_%s_t(b, self()); }"\
                    % (base, base, base), 1)
            for type_ in sum.types:
                self.emit("""void visit_%s(const %s_t & /* x */) { throw LCompilersException("visit_%s() not implemented"); }""" \
                        % (type_.name, type_.name, type_.name), 2)

class DefaultLookupNameVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Walk Visitor base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class DefaultLookupNameVisitor : public BaseVisitor<StructType>")
        self.emit("{")
        self.emit("private:")
        self.emit("    StructType& self() { return static_cast<StructType&>(*this); }")
        self.emit("public:")
        self.emit("uint32_t pos;", 1)
        self.emit("uint32_t min_span = UINT32_MAX;", 1)
        self.emit("ASR::asr_t* node_to_return = nullptr;", 1)
        self.emit("bool test_loc_and_set_span(Location loc) {", 1)
        self.emit("uint32_t first = loc.first;", 2)
        self.emit("uint32_t last = loc.last;", 2)
        self.emit("if (first <= pos && pos <= last) {", 2)
        self.emit("uint32_t span = last - first;", 3)
        self.emit("if (span < min_span) {", 3)
        self.emit("min_span = span;", 4)
        self.emit("return true;", 4)
        self.emit("}", 3)
        self.emit("}", 2)
        self.emit("return false;", 2)
        self.emit("}", 1)
        self.emit("void handle_symbol(const symbol_t* sym) {", 1)
        self.emit("switch(sym->type) {", 2)
        self.emit("case ASR::symbolType::Program: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((Program_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::Module: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((Module_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::Function: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((Function_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::GenericProcedure: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((GenericProcedure_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::CustomOperator: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((CustomOperator_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::ExternalSymbol: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((ExternalSymbol_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::Struct: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((Struct_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::Enum: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((Enum_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::Union: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((Union_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::Variable: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((Variable_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::StructMethodDeclaration: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((StructMethodDeclaration_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::AssociateBlock: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((AssociateBlock_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::Block: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((Block_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::Requirement: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((Requirement_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::Template: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((Template_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::Namelist: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((Variable_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::BlockData: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((BlockData_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::CommonBlock: {", 3)
        self.emit("node_to_return = ( ASR::asr_t* ) ((CommonBlock_t*)sym);", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("case ASR::symbolType::ScopedVariableAttribute: {", 3)
        self.emit("node_to_return = (ASR::asr_t*)sym;", 4)
        self.emit("return;", 4)
        self.emit("}", 3)
        self.emit("}", 2)
        self.emit("}", 1)
        self.emit("static inline const ASR::symbol_t *symbol_get_past_external_(ASR::symbol_t *f) {", 1)
        self.emit("if (f->type == ASR::symbolType::ExternalSymbol) {", 2)
        self.emit("ASR::ExternalSymbol_t *e = ASR::down_cast<ASR::ExternalSymbol_t>(f);", 3)
        self.emit("LCOMPILERS_ASSERT(!ASR::is_a<ASR::ExternalSymbol_t>(*e->m_external));", 3)
        self.emit("return e->m_external;", 3)
        self.emit("} else {", 2)
        self.emit("return f;", 3)
        self.emit("}", 2)
        self.emit("}", 1)
        super(DefaultLookupNameVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        if not (isinstance(tp.value, asdl.Sum) and
                is_simple_sum(tp.value)):
            super(DefaultLookupNameVisitor, self).visitType(tp, tp.name)

    def visitProduct(self, prod, name):
        self.make_visitor(name, prod.fields)

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields)

    def make_visitor(self, name, fields):
        # if (test_loc_and_set_span(x.base.base.loc)) {
        #     node_to_return = (ASR::asr_t*) &x;
        # }
        self.emit("void visit_%s(const %s_t &x) {" % (name, name), 1)
        self.used = False
        have_body = False
        have_symbol = False
        sym_field_name = ""
        for field in fields:
            if ( not have_symbol and field.type == "symbol" and field.seq == False):
                have_symbol = True
                sym_field_name = field.name
            self.visitField(field)
        if not self.used:
            # Note: a better solution would be to change `&x` to `& /* x */`
            # above, but we would need to change emit to return a string.
            self.emit("(void)x; // Suppress unused warning", 2)
        if name in products:
            self.emit("if (test_loc_and_set_span(x.loc)) {", 2)
        else:
            self.emit("if (test_loc_and_set_span(x.base.base.loc)) {", 2)
        if ( have_symbol and name != "Variable" ):
            self.emit(f"self().handle_symbol(self().symbol_get_past_external_(x.m_{sym_field_name}));", 3)
        else:
            self.emit("node_to_return = (ASR::asr_t*) &x;", 3)
        self.emit("}", 2)
        self.emit("}", 1)

    def visitField(self, field):
        if (field.type not in asdl.builtin_types and
            field.type not in self.data.simple_types):
            level = 2
            if field.seq:
                self.used = True
                self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                if field.type in products:
                    self.emit("    self().visit_%s(x.m_%s[i]);" % (field.type, field.name), level)

                else:
                    if field.type != "symbol":
                        self.emit("    self().visit_%s(*x.m_%s[i]);" % (field.type, field.name), level)
                self.emit("}", level)
            else:
                if field.type in products:
                    self.used = True
                    if field.opt:
                        self.emit("if (x.m_%s)" % field.name, 2)
                        level = 3
                    if field.opt:
                        self.emit("self().visit_%s(*x.m_%s);" % (field.type, field.name), level)
                    else:
                        self.emit("self().visit_%s(x.m_%s);" % (field.type, field.name), level)
                else:
                    if field.type != "symbol":
                        self.used = True
                        if field.opt:
                            self.emit("if (x.m_%s)" % field.name, 2)
                            level = 3
                        self.emit("self().visit_%s(*x.m_%s);" % (field.type, field.name), level)
        elif field.type == "symbol_table" and field.name in["symtab",
                "global_scope"]:
            self.used = True
            self.emit("for (auto &a : x.m_%s->get_scope()) {" % field.name, 2)
            self.emit(  "this->visit_symbol(*a.second);", 3)
            self.emit("}", 2)

class ASTWalkVisitorVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Walk Visitor base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class BaseWalkVisitor : public BaseVisitor<StructType>")
        self.emit("{")
        self.emit("private:")
        self.emit("    StructType& self() { return static_cast<StructType&>(*this); }")
        self.emit("public:")
        self.emit("    bool visit_compile_time_value = true;")
        super(ASTWalkVisitorVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        if not (isinstance(tp.value, asdl.Sum) and
                is_simple_sum(tp.value)):
            super(ASTWalkVisitorVisitor, self).visitType(tp, tp.name)

    def visitProduct(self, prod, name):
        self.make_visitor(name, prod.fields)

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields)

    def make_visitor(self, name, fields):
        self.emit("void visit_%s(const %s_t &x) {" % (name, name), 1)
        self.used = False
        have_body = False
        for field in fields:
            self.visitField(field)
        if not self.used:
            # Note: a better solution would be to change `&x` to `& /* x */`
            # above, but we would need to change emit to return a string.
            self.emit("(void)x; // Suppress unused warning", 2)
        self.emit("}", 1)

    def visitField(self, field):
        if (field.type not in asdl.builtin_types and
            field.type not in self.data.simple_types):
            level = 2
            if field.seq:
                self.used = True
                self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                if field.type in products:
                    self.emit("    self().visit_%s(x.m_%s[i]);" % (field.type, field.name), level)
                else:
                    if field.type != "symbol":
                        self.emit("    self().visit_%s(*x.m_%s[i]);" % (field.type, field.name), level)
                self.emit("}", level)
            else:
                if field.type in products:
                    self.used = True
                    if field.opt:
                        if field.name == "value":
                            self.emit("if (x.m_%s && visit_compile_time_value)" % field.name, 2)
                        else:
                            self.emit("if (x.m_%s)" % field.name, 2)
                        level = 3
                    if field.opt:
                        self.emit("self().visit_%s(*x.m_%s);" % (field.type, field.name), level)
                    else:
                        self.emit("self().visit_%s(x.m_%s);" % (field.type, field.name), level)
                else:
                    if field.type != "symbol":
                        self.used = True
                        if field.opt:
                            if field.name == "value":
                                self.emit("if (x.m_%s && visit_compile_time_value)" % field.name, 2)
                            else:
                                self.emit("if (x.m_%s)" % field.name, 2)
                            level = 3
                        self.emit("self().visit_%s(*x.m_%s);" % (field.type, field.name), level)
        elif field.type == "symbol_table" and field.name in["symtab",
                "global_scope"]:
            self.used = True
            self.emit("for (auto &a : x.m_%s->get_scope()) {" % field.name, 2)
            self.emit(  "this->visit_symbol(*a.second);", 3)
            self.emit("}", 2)

class ASRPassWalkVisitorVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Walk Visitor base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class ASRPassBaseWalkVisitor : public BaseVisitor<StructType>")
        self.emit("{")
        self.emit("private:")
        self.emit("    StructType& self() { return static_cast<StructType&>(*this); }")
        self.emit("public:")
        self.emit("    SymbolTable* current_scope=nullptr;")
        self.emit("    void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {")
        self.emit("    for (size_t i = 0; i < n_body; i++) {", 1)
        self.emit("        self().visit_stmt(*m_body[i]);", 1)
        self.emit("    }", 1)
        self.emit("}", 1)
        super(ASRPassWalkVisitorVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        if not (isinstance(tp.value, asdl.Sum) and
                is_simple_sum(tp.value)):
            super(ASRPassWalkVisitorVisitor, self).visitType(tp, tp.name)

    def visitProduct(self, prod, name):
        self.make_visitor(name, prod.fields)

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields)

    def make_visitor(self, name, fields):
        self.emit("void visit_%s(const %s_t &x) {" % (name, name), 1)
        is_symtab_present = False
        is_stmt_present = False
        symtab_field_name = ""
        for field in fields:
            if field.type == "stmt":
                is_stmt_present = True
            if field.type == "symbol_table":
                is_symtab_present = True
                symtab_field_name = field.name
            if is_stmt_present and is_symtab_present:
                break
        if is_stmt_present and name not in ("Assignment", "ForAllSingle", "FileRead", "FileWrite"):
            self.emit("    %s_t& xx = const_cast<%s_t&>(x);" % (name, name), 1)
        self.used = False

        if is_symtab_present:
            self.emit("SymbolTable* current_scope_copy = current_scope;", 2)
            self.emit("current_scope = x.m_%s;" % symtab_field_name, 2)

        for field in fields:
            self.visitField(field)
        if not self.used:
            # Note: a better solution would be to change `&x` to `& /* x */`
            # above, but we would need to change emit to return a string.
            self.emit("(void)x; // Suppress unused warning", 2)

        if is_symtab_present:
            self.emit("current_scope = current_scope_copy;", 2)

        self.emit("}", 1)

    def visitField(self, field):
        if (field.type not in asdl.builtin_types and
            field.type not in self.data.simple_types):
            level = 2
            if field.seq:
                if field.type == "stmt":
                    self.emit("self().transform_stmts(xx.m_%s, xx.n_%s);" % (field.name, field.name), level)
                    return
                self.used = True
                self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                if field.type in products:
                    self.emit("    self().visit_%s(x.m_%s[i]);" % (field.type, field.name), level)
                else:
                    if field.type != "symbol":
                        self.emit("    self().visit_%s(*x.m_%s[i]);" % (field.type, field.name), level)
                self.emit("}", level)
            else:
                if field.type in products:
                    self.used = True
                    if field.opt:
                        self.emit("if (x.m_%s)" % field.name, 2)
                        level = 3
                    if field.opt:
                        self.emit("self().visit_%s(*x.m_%s);" % (field.type, field.name), level)
                    else:
                        self.emit("self().visit_%s(x.m_%s);" % (field.type, field.name), level)
                else:
                    if field.type != "symbol":
                        self.used = True
                        if field.opt:
                            self.emit("if (x.m_%s)" % field.name, 2)
                            level = 3
                        self.emit("self().visit_%s(*x.m_%s);" % (field.type, field.name), level)
        elif field.type == "symbol_table" and field.name in["symtab",
                "global_scope"]:
            self.used = True
            self.emit("for (auto &a : x.m_%s->get_scope()) {" % field.name, 2)
            self.emit(  "this->visit_symbol(*a.second);", 3)
            self.emit("}", 2)

def emit_save_by_reference(visitor, name, x):
    """Before the arguments of the call `name` are replaced."""
    if name in ("FunctionCall", "SubroutineCall"):
        visitor.emit("std::vector<bool> by_reference = "
            "ASRUtils::get_by_reference(%sm_args, %sn_args);" % (x, x), 2)


def emit_limit_by_reference(visitor, name, x):
    """After the arguments of `name` were replaced: those that cannot be passed
    by reference to it are passed by value."""
    if name in ("FunctionCall", "SubroutineCall"):
        visitor.emit("ASRUtils::limit_by_reference(%sm_args, %sn_args, %sm_name, "
            "by_reference);" % (x, x, x), 2)
    elif name in ("StructConstructor", "StructConstant"):
        visitor.emit("ASRUtils::set_by_value(%sm_args, %sn_args);" % (x, x), 2)
    elif name == "GpuKernelLaunch":
        visitor.emit("ASRUtils::set_launch_by_reference(%sm_args, %sn_args);" % (x, x), 2)


class CallReplacerOnExpressionsVisitor(ASDLVisitor):

    def __init__(self, stream, data):
        self.current_expr_copy_variable_count = 0
        super(CallReplacerOnExpressionsVisitor, self).__init__(stream, data)

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Walk Visitor base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class CallReplacerOnExpressionsVisitor : public BaseVisitor<StructType>")
        self.emit("{")
        self.emit("private:")
        self.emit("    StructType& self() { return static_cast<StructType&>(*this); }")
        self.emit("public:")
        self.emit("    bool call_replacer_on_value=true;")
        self.emit("    bool visit_expr_after_replacement=true;")
        self.emit("    ASR::expr_t** current_expr=nullptr;")
        self.emit("    SymbolTable* current_scope=nullptr;")
        self.emit("")
        self.emit("    void call_replacer() {}")
        self.emit("    // An interned type holds only constants and is shared, so "
            "nothing in it")
        self.emit("    // is replaced.")
        self.emit("    void visit_ttype(const ASR::ttype_t &x) {")
        self.emit("        if (x.intern_id != 0) return;")
        self.emit("        BaseVisitor<StructType>::visit_ttype(x);")
        self.emit("    }")
        self.emit("    void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {")
        self.emit("    for (size_t i = 0; i < n_body; i++) {", 1)
        self.emit("        self().visit_stmt(*m_body[i]);", 1)
        self.emit("    }", 1)
        self.emit("    }")
        super(CallReplacerOnExpressionsVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        if not (isinstance(tp.value, asdl.Sum) and
                is_simple_sum(tp.value)):
            super(CallReplacerOnExpressionsVisitor, self).visitType(tp, tp.name)

    def visitProduct(self, prod, name):
        self.make_visitor(name, prod.fields)

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields)

    def make_visitor(self, name, fields):
        self.emit("void visit_%s(const %s_t &x) {" % (name, name), 1)
        is_symtab_present = False
        is_stmt_present = False
        symtab_field_name = ""
        for field in fields:
            if field.type == "stmt":
                is_stmt_present = True
            if field.type == "symbol_table":
                is_symtab_present = True
                symtab_field_name = field.name
            if is_stmt_present and is_symtab_present:
                break
        if is_stmt_present and name not in ("Assignment", "ForAllSingle", "FileRead", "FileWrite"):
            self.emit("    %s_t& xx = const_cast<%s_t&>(x);" % (name, name), 1)
        self.used = False
        if name != "call_arg":
            self.insert_call_replacer_on_value_check = True
        else:
            self.insert_call_replacer_on_value_check = False

        if is_symtab_present:
            self.emit("SymbolTable* current_scope_copy = current_scope;", 2)
            self.emit("current_scope = x.m_%s;" % symtab_field_name, 2)

        if name == "call_arg":
            self.emit("ASR::expr_t* old_base = ASRUtils::get_designator_base(x.m_value);", 2)
        emit_save_by_reference(self, name, "x.")
        for field in fields:
            self.visitField(field)
        if name == "call_arg":
            self.emit("ASRUtils::update_by_reference(const_cast<call_arg_t&>(x), old_base);", 2)
        emit_limit_by_reference(self, name, "x.")
        if not self.used:
            # Note: a better solution would be to change `&x` to `& /* x */`
            # above, but we would need to change emit to return a string.
            self.emit("(void)x; // Suppress unused warning", 2)

        if is_symtab_present:
            self.emit("current_scope = current_scope_copy;", 2)
        self.emit("}", 1)

    def insert_call_replacer_code(self, name, level, opt, index=""):
        one_or_zero = (name == "value" or name == "symbolic_value") and opt and self.insert_call_replacer_on_value_check
        if one_or_zero:
            self.emit("if (call_replacer_on_value) {", level)
        self.emit("ASR::expr_t** current_expr_copy_%d = current_expr;" % (self.current_expr_copy_variable_count), level + one_or_zero)
        self.emit("current_expr = const_cast<ASR::expr_t**>(&(x.m_%s%s));" % (name, index), level + one_or_zero)
        self.emit("self().call_replacer();", level + one_or_zero)
        self.emit("current_expr = current_expr_copy_%d;" % (self.current_expr_copy_variable_count), level + one_or_zero)
        if one_or_zero:
            self.emit("}", level)
        self.current_expr_copy_variable_count += 1

    def visitField(self, field):
        if (field.type not in asdl.builtin_types and
            field.type not in self.data.simple_types):
            level = 2
            if field.seq:
                if field.type == "stmt":
                    self.emit("self().transform_stmts(xx.m_%s, xx.n_%s);" % (field.name, field.name), level)
                    return
                self.used = True
                self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                if field.type in products:
                    if field.type == "expr":
                        self.insert_call_replacer_code(field.name, level + 1, field.opt, "[i]")
                        self.emit("if( x.m_%s[i] && visit_expr_after_replacement )" % (field.name), level)
                    self.emit("    self().visit_%s(x.m_%s[i]);" % (field.type, field.name), level)
                else:
                    if field.type != "symbol":
                        if field.type == "expr":
                            self.insert_call_replacer_code(field.name, level + 1, field.opt, "[i]")
                            self.emit("if( x.m_%s[i] && visit_expr_after_replacement )" % (field.name), level + 1)
                        self.emit("    self().visit_%s(*x.m_%s[i]);" % (field.type, field.name), level)
                self.emit("}", level)
            else:
                if field.type in products:
                    self.used = True
                    if field.opt:
                        self.emit("if (x.m_%s) {" % field.name, 2)
                        level = 3
                        if field.type == "expr":
                            self.insert_call_replacer_code(field.name, level, field.opt)
                            self.emit("if( x.m_%s && visit_expr_after_replacement )" % (field.name), level)
                    if field.opt:
                        self.emit("self().visit_%s(*x.m_%s);" % (field.type, field.name), level)
                        self.emit("}", 2)
                    else:
                        self.emit("self().visit_%s(x.m_%s);" % (field.type, field.name), level)
                else:
                    if field.type != "symbol":
                        self.used = True
                        if field.opt:
                            self.emit("if (x.m_%s) {" % field.name, 2)
                            level = 3
                        if field.type == "expr":
                            self.insert_call_replacer_code(field.name, level, field.opt)
                            self.emit("if( x.m_%s && visit_expr_after_replacement )" % (field.name), level)
                        self.emit("self().visit_%s(*x.m_%s);" % (field.type, field.name), level)
                        if field.opt:
                            self.emit("}", 2)
        elif field.type == "symbol_table" and field.name in["symtab",
                "global_scope"]:
            self.used = True
            self.emit("for (auto &a : x.m_%s->get_scope()) {" % field.name, 2)
            self.emit(  "this->visit_symbol(*a.second);", 3)
            self.emit("}", 2)

# This class generates a visitor that prints the tree structure of AST/ASR
class TreeVisitorVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Tree Visitor base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class TreeBaseVisitor : public BaseVisitor<StructType>")
        self.emit("{")
        self.emit("private:")
        self.emit(  "StructType& self() { return static_cast<StructType&>(*this); }", 1)
        self.emit("public:")
        self.emit(  "std::string s, indtd;", 1)
        self.emit(  "bool use_colors;", 1)
        self.emit(  "bool start_line = true;", 1)
        self.emit(  'bool last, attached;', 1)
        self.emit(  "int indent_level = 0, indent_spaces = 2, lvl = 0;", 1)
        self.emit("public:")
        self.emit(  "TreeBaseVisitor() : use_colors(false), last(true), attached(false) { s.reserve(100000); }", 1)
        self.emit(  "void inc_indent() {", 1)
        self.emit(      "indent_level++;", 2)
        self.emit(      'indtd += "  ";', 2)
        self.emit(  "}", 1)
        self.emit(  "void inc_lindent() {", 1)
        self.emit(      "indent_level++;", 2)
        self.emit(      'indtd += "| ";', 2)
        self.emit(  "}", 1)
        self.emit(  "void dec_indent() {", 1)
        self.emit(      "indent_level--;", 2)
        self.emit(      "LCOMPILERS_ASSERT(indent_level >= 0);", 2)
        self.emit(      "indtd = indtd.substr(0, indent_level*indent_spaces);",2)
        self.emit(  "}", 1)
        self.mod = mod
        super(TreeVisitorVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        super(TreeVisitorVisitor, self).visitType(tp, tp.name)

    def visitSum(self, sum, *args):
        assert isinstance(sum, asdl.Sum)
        if is_simple_sum(sum):
            name = args[0] + "Type"
            self.make_simple_sum_visitor(name, sum.types)
        else:
            for tp in sum.types:
                self.visit(tp, *args)

    def visitProduct(self, prod, name):
        self.make_visitor(name, prod.fields, False)

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields, True)

    def make_visitor(self, name, fields, cons):
        self.emit("void visit_%s(const %s_t &x) {" % (name, name), 1)
        self.emit(          'if(!attached) {', 2)
        self.emit(              'if(start_line) {', 3)
        self.emit(                  'start_line = false;', 4)
        self.emit(                  's.append(indtd);', 4)
        self.emit(              '} else {', 3)
        self.emit(                  's.append("\\n"+indtd);', 4)
        self.emit(              '}', 3)
        self.emit(              'last ? s.append("└-") : s.append("|-");', 3)
        self.emit(          '}', 2)
        self.emit(          'last ? inc_indent() : inc_lindent();', 2)
        self.emit(          'attached = true;', 2)
        self.emit(          'last = false;', 2)
        if cons:
            self.emit(    'if (use_colors) {', 2)
            self.emit(        's.append(color(style::bold));', 3)
            self.emit(        's.append(color(fg::magenta));', 3)
            self.emit(    '}', 2)
            self.emit(    's.append("%s");' % name, 2)
            self.emit(    'if (use_colors) {', 2)
            self.emit(        's.append(color(fg::reset));', 3)
            self.emit(        's.append(color(style::reset));', 3)
            self.emit(    '}', 2)
        self.used = False
        for n, field in enumerate(fields):
            if field.opt and field.type in products:
                self.emit("if (x.m_%s) {" % field.name, 2)
            self.visitField(field, cons, n == len(fields)-1)
            if field.opt and field.type in products:
                self.emit("}", 2)
        self.emit(    'dec_indent();', 2)
        if not self.used:
            # Note: a better solution would be to change `&x` to `& /* x */`
            # above, but we would need to change emit to return a string.
            self.emit("(void)x; // Suppress unused warning", 2)
        self.emit("}", 1)

    def make_simple_sum_visitor(self, name, types):
        self.emit("void visit_%s(const %s &x) {" % (name, name), 1)
        self.emit(    'if (use_colors) {', 2)
        self.emit(        's.append(color(style::bold));', 3)
        self.emit(        's.append(color(fg::green));', 3)
        self.emit(    '}', 2)
        self.emit(    'switch (x) {', 2)
        for tp in types:
            self.emit(    'case (%s::%s) : {' % (name, tp.name), 3)
            self.emit(      's.append("%s");' % (tp.name), 4)
            self.emit(     ' break; }',3)
        self.emit(    '}', 2)
        self.emit(    'if (use_colors) {', 2)
        self.emit(        's.append(color(fg::reset));', 3)
        self.emit(        's.append(color(style::reset));', 3)
        self.emit(    '}', 2)
        self.emit("}", 1)

    def visitField(self, field, cons, last):
        arr = '└-' if last else '|-'
        if (field.type not in asdl.builtin_types and
            field.type not in self.data.simple_types):
            self.used = True
            level = 2
            if field.type in products:
                if field.opt:
                    template = "self().visit_%s(*x.m_%s);" % (field.type, field.name)
                else:
                    template = "self().visit_%s(x.m_%s);" % (field.type, field.name)
            else:
                template = "self().visit_%s(*x.m_%s);" % (field.type, field.name)
            if field.seq:
                self.emit('s.append("\\n" + indtd + "%s" + "%s=\u21a7");' % (arr, field.name), level)
                self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                self.emit(  'inc_indent();' if last else 'inc_lindent();', level+1)
                self.emit(  'last = i == x.n_%s-1;' % field.name, level+1)
                self.emit(  'attached = false;', level+1)
                if field.type in sums:
                    self.emit("self().visit_%s(*x.m_%s[i]);" % (field.type, field.name), level+1)
                else:
                    self.emit("self().visit_%s(x.m_%s[i]);" % (field.type, field.name), level+1)
                self.emit(  'dec_indent();', level+1)
                self.emit("}", level)
            elif field.opt:
                self.emit('s.append("\\n" + indtd + "%s" + "%s=");' % (arr, field.name), 2)
                if last:
                    self.emit('last = true;', 2)
                self.emit("if (x.m_%s) {" % field.name, 2)
                self.emit(template, 3)
                self.emit("} else {", 2)
                self.emit(    's.append("()");', 3)
                self.emit(    'last = false;', 2)
                self.emit(    'attached = false;', 2)
                self.emit("}", 2)
            else:
                self.emit('s.append("\\n" + indtd + "%s" + "%s=");' % (arr, field.name), level)
                if last:
                    self.emit('last = true;', level)
                self.emit('attached = true;', level)
                self.emit(template, level)
        else:
            if field.type == "identifier":
                if field.seq:
                    assert not field.opt
                    level = 2
                    self.emit('s.append("\\n" + indtd + "%s" + "%s=");' % (arr, field.name), level)
                    self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                    self.emit(  "s.append(x.m_%s[i]);" % (field.name), level+1)
                    self.emit(  'if (i < x.n_%s-1) s.append(" ");' % (field.name), level+1)
                    self.emit("}", level)
                else:
                    if field.opt:
                        self.emit('s.append("\\n" + indtd + "%s" + "%s=");' % (arr, field.name), 2)
                        self.emit("if (x.m_%s) {" % field.name, 2)
                        self.emit(    's.append(x.m_%s);' % field.name, 3)
                        self.emit("} else {", 2)
                        self.emit(    's.append("()");', 3)
                        self.emit("}", 2)
                    else:
                        self.emit('s.append("\\n" + indtd + "%s" + "%s=");' % (arr, field.name), 2)
                        self.emit('s.append(x.m_%s);' % field.name, 2)
            elif field.type == "node":
                assert not field.opt
                assert field.seq
                level = 2
                self.emit('s.append("\\n" + indtd + "%s" + "%s=\u21a7");' % (arr, field.name), level)
                self.emit('attached = false;', level)
                self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                mod_name = self.mod.name.lower()
                self.emit(  'inc_indent();' if last else 'inc_lindent();', level+1)
                self.emit(  'last = i == x.n_%s-1;' % field.name, level+1)
                self.emit(  'attached = false;', level+1)
                self.emit(  "self().visit_%s(*x.m_%s[i]);" % (mod_name, field.name), level+1)
                self.emit(  'dec_indent();', level+1)
                self.emit("}", level)
            elif field.type == "symbol_table":
                assert not field.opt
                assert not field.seq
                if field.name == "parent_symtab":
                    level = 2
                    self.emit('s.append("\\n" + indtd + "%s" + "%s=");' % (arr, field.name), level)
                    self.emit('s.append(x.m_%s->get_counter());' % field.name, level)
                else:
                    level = 2
                    self.emit('s.append("\\n" + indtd + "%s");' % arr, level)
                    self.emit('inc_lindent();', level)
                    self.emit('if (use_colors) {', level)
                    self.emit(    's.append(color(fg::yellow));', level+1)
                    self.emit('}', level)
                    self.emit('s.append("SymbolTable");', level)
                    self.emit('if (use_colors) {', level)
                    self.emit(    's.append(color(fg::reset));', level+1)
                    self.emit('}', level)
                    self.emit(      's.append("\\n" + indtd + "|-counter=");', level)
                    self.emit(      's.append(x.m_%s->get_counter());' % field.name, level)
                    self.emit('size_t i = 0;', level)
                    self.emit('s.append("\\n" + indtd + "└-scope=\u21a7");', level)
                    self.emit('for (auto &a : x.m_%s->get_scope()) {' % field.name, level)
                    self.emit(      'i++;', level+1)
                    self.emit(      'inc_indent();', level+1)
                    self.emit(      'last = i == x.m_%s->get_scope().size();' % field.name, level+1)
                    self.emit(      's.append("\\n" + indtd + (last ? "└-" : "|-") + a.first + ": ");', level+1)
                    self.emit(      'this->visit_symbol(*a.second);', level+1)
                    self.emit(      'dec_indent();', level+1)
                    self.emit('}', level)
                    self.emit('dec_indent();', level)
            elif field.type == "string" and not field.seq:
                if field.opt:
                    self.emit('s.append("\\n" + indtd + "%s" + "%s=");' % (arr, field.name), 2)
                    self.emit("if (x.m_%s) {" % field.name, 2)
                    self.emit(    's.append("\\"" + std::string(x.m_%s) + "\\"");' % field.name, 3)
                    self.emit("} else {", 2)
                    self.emit(    's.append("()");', 3)
                    self.emit("}", 2)
                else:
                    self.emit('s.append("\\n" + indtd + "%s" + "%s=");' % (arr, field.name), 2)
                    self.emit('s.append("\\"" + std::string(x.m_%s) + "\\"");' % field.name, 2)
            elif field.type == "int" and not field.seq:
                if field.opt:
                    self.emit('s.append("\\n" + indtd + "%s" + "%s=");' % (arr, field.name), 2)
                    self.emit("if (x.m_%s) {" % field.name, 2)
                    self.emit(    's.append(std::to_string(x.m_%s));' % field.name, 3)
                    self.emit("} else {", 2)
                    self.emit(    's.append("()");', 3)
                    self.emit("}", 2)
                else:
                    self.emit('s.append("\\n" + indtd + "%s" + "%s=");' % (arr, field.name), 2)
                    self.emit('s.append(std::to_string(x.m_%s));' % field.name, 2)
            elif field.type == "float" and not field.seq and not field.opt:
                self.emit('s.append("\\n" + indtd + "%s" + "%s=");' % (arr, field.name), 2)
                self.emit('s.append(std::to_string(x.m_%s));' % field.name, 2)
            elif field.type == "bool" and not field.seq and not field.opt:
                self.emit('s.append("\\n" + indtd + "%s" + "%s=");' % (arr, field.name), 2)
                self.emit("if (x.m_%s) {" % field.name, 2)
                self.emit(    's.append(".true.");', 3)
                self.emit("} else {", 2)
                self.emit(    's.append(".false.");', 3)
                self.emit("}", 2)
            elif field.type in self.data.simple_types:
                if field.opt:
                    self.emit('s.append("Unimplementedopt");', 2)
                else:
                    self.emit('s.append("\\n" + indtd + "%s" + "%sType=");' % (arr, field.type), 2)
                    self.emit('visit_%sType(x.m_%s);' \
                            % (field.type, field.name), 2)
            else:
                self.emit('s.append("Unimplemented' + field.type + '");', 2)


class ExprStmtDuplicatorVisitor(ASDLVisitor):

    def __init__(self, stream, data):
        self.duplicate_stmt = []
        self.duplicate_expr = []
        self.duplicate_ttype = []
        self.ttype_names = []
        self.duplicate_case_stmt = []
        self.duplicate_type_stmt = []
        self.duplicate_rank_stmt = []
        self.duplicate_omp_clause = []
        self.is_stmt = False
        self.is_expr = False
        self.is_ttype = False
        self.is_case_stmt = False
        self.is_type_stmt = False
        self.is_rank_stmt = False
        self.is_omp_clause = False
        self.is_product = False
        super(ExprStmtDuplicatorVisitor, self).__init__(stream, data)

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Expression and statement Duplicator class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class BaseExprStmtDuplicator {")
        self.emit("public:")
        self.emit("    StructType& self() { return static_cast<StructType&>(*this); }")
        self.emit("")
        self.emit("    Allocator &al;")
        self.emit("    bool success;")
        self.emit("    bool allow_procedure_calls;")
        self.emit("    bool allow_reshape;")
        self.emit("")
        self.emit("    BaseExprStmtDuplicator(Allocator& al_) : al(al_), success(false), allow_procedure_calls(true), allow_reshape(true) {}")
        self.emit("")
        self.duplicate_stmt.append(("    ASR::stmt_t* duplicate_stmt(ASR::stmt_t* x) {", 0))
        self.duplicate_stmt.append(("    if( !x ) {", 1))
        self.duplicate_stmt.append(("    return nullptr;", 2))
        self.duplicate_stmt.append(("    }", 1))
        self.duplicate_stmt.append(("", 0))
        self.duplicate_stmt.append(("    switch(x->type) {", 1))

        self.duplicate_expr.append(("    ASR::expr_t* duplicate_expr(ASR::expr_t* x) {", 0))
        self.duplicate_expr.append(("    if( !x ) {", 1))
        self.duplicate_expr.append(("    return nullptr;", 2))
        self.duplicate_expr.append(("    }", 1))
        self.duplicate_expr.append(("", 0))
        self.duplicate_expr.append(("    switch(x->type) {", 1))

        self.duplicate_ttype.append(("    ASR::ttype_t* duplicate_ttype(ASR::ttype_t* x) {", 0))
        self.duplicate_ttype.append(("    if( !x ) {", 1))
        self.duplicate_ttype.append(("    return nullptr;", 2))
        self.duplicate_ttype.append(("    }", 1))
        # An interned type holds only values, and its copy is the same node,
        # if it is a type of `al`. While interning is paused the caller wants
        # a copy it may change.
        self.duplicate_ttype.append(("    if (!rewrites_types() && ttype_is_own_interned(al, x)) {", 1))
        self.duplicate_ttype.append(("        return x;", 1))
        self.duplicate_ttype.append(("    }", 1))
        self.duplicate_ttype.append(("", 0))
        self.duplicate_ttype.append(("    switch(x->type) {", 1))

        self.duplicate_case_stmt.append(("    ASR::case_stmt_t* duplicate_case_stmt(ASR::case_stmt_t* x) {", 0))
        self.duplicate_case_stmt.append(("    if( !x ) {", 1))
        self.duplicate_case_stmt.append(("    return nullptr;", 2))
        self.duplicate_case_stmt.append(("    }", 1))
        self.duplicate_case_stmt.append(("", 0))
        self.duplicate_case_stmt.append(("    switch(x->type) {", 1))

        self.duplicate_type_stmt.append(("    ASR::type_stmt_t* duplicate_type_stmt(ASR::type_stmt_t* x) {", 0))
        self.duplicate_type_stmt.append(("    if( !x ) {", 1))
        self.duplicate_type_stmt.append(("    return nullptr;", 2))
        self.duplicate_type_stmt.append(("    }", 1))
        self.duplicate_type_stmt.append(("", 0))
        self.duplicate_type_stmt.append(("    switch(x->type) {", 1))

        self.duplicate_rank_stmt.append(("    ASR::rank_stmt_t* duplicate_rank_stmt(ASR::rank_stmt_t* x) {", 0))
        self.duplicate_rank_stmt.append(("    if( !x ) {", 1))
        self.duplicate_rank_stmt.append(("    return nullptr;", 2))
        self.duplicate_rank_stmt.append(("    }", 1))
        self.duplicate_rank_stmt.append(("", 0))
        self.duplicate_rank_stmt.append(("    switch(x->type) {", 1))

        self.duplicate_omp_clause.append(("    ASR::omp_clause_t* duplicate_omp_clause(ASR::omp_clause_t* x) {", 0))
        self.duplicate_omp_clause.append(("    if( !x ) {", 1))
        self.duplicate_omp_clause.append(("    return nullptr;", 2))
        self.duplicate_omp_clause.append(("    }", 1))
        self.duplicate_omp_clause.append(("", 0))
        self.duplicate_omp_clause.append(("    switch(x->type) {", 1))

        super(ExprStmtDuplicatorVisitor, self).visitModule(mod)
        self.duplicate_stmt.append(("    default: {", 2))
        self.duplicate_stmt.append(('    LCOMPILERS_ASSERT_MSG(false, "Duplication of " + std::to_string(x->type) + " statement is not supported yet.");', 3))
        self.duplicate_stmt.append(("    }", 2))
        self.duplicate_stmt.append(("    }", 1))
        self.duplicate_stmt.append(("", 0))
        self.duplicate_stmt.append(("    return nullptr;", 1))
        self.duplicate_stmt.append(("    }", 0))

        self.duplicate_expr.append(("    default: {", 2))
        self.duplicate_expr.append(('    LCOMPILERS_ASSERT_MSG(false, "Duplication of " + std::to_string(x->type) + " expression is not supported yet.");', 3))
        self.duplicate_expr.append(("    }", 2))
        self.duplicate_expr.append(("    }", 1))
        self.duplicate_expr.append(("", 0))
        self.duplicate_expr.append(("    return nullptr;", 1))
        self.duplicate_expr.append(("    }", 0))

        self.duplicate_ttype.append(("    default: {", 2))
        self.duplicate_ttype.append(('    LCOMPILERS_ASSERT_MSG(false, "Duplication of " + std::to_string(x->type) + " type is not supported yet.");', 3))
        self.duplicate_ttype.append(("    }", 2))
        self.duplicate_ttype.append(("    }", 1))
        self.duplicate_ttype.append(("", 0))
        self.duplicate_ttype.append(("    return nullptr;", 1))
        self.duplicate_ttype.append(("    }", 0))

        self.duplicate_case_stmt.append(("    default: {", 2))
        self.duplicate_case_stmt.append(('    LCOMPILERS_ASSERT_MSG(false, "Duplication of " + std::to_string(x->type) + " case statement is not supported yet.");', 3))
        self.duplicate_case_stmt.append(("    }", 2))
        self.duplicate_case_stmt.append(("    }", 1))
        self.duplicate_case_stmt.append(("", 0))
        self.duplicate_case_stmt.append(("    return nullptr;", 1))
        self.duplicate_case_stmt.append(("    }", 0))

        self.duplicate_type_stmt.append(("    default: {", 2))
        self.duplicate_type_stmt.append(('    LCOMPILERS_ASSERT_MSG(false, "Duplication of " + std::to_string(x->type) + " case statement is not supported yet.");', 3))
        self.duplicate_type_stmt.append(("    }", 2))
        self.duplicate_type_stmt.append(("    }", 1))
        self.duplicate_type_stmt.append(("", 0))
        self.duplicate_type_stmt.append(("    return nullptr;", 1))
        self.duplicate_type_stmt.append(("    }", 0))

        self.duplicate_rank_stmt.append(("    default: {", 2))
        self.duplicate_rank_stmt.append(('    LCOMPILERS_ASSERT_MSG(false, "Duplication of " + std::to_string(x->type) + " rank statement is not supported yet.");', 3))
        self.duplicate_rank_stmt.append(("    }", 2))
        self.duplicate_rank_stmt.append(("    }", 1))
        self.duplicate_rank_stmt.append(("", 0))
        self.duplicate_rank_stmt.append(("    return nullptr;", 1))
        self.duplicate_rank_stmt.append(("    }", 0))

        for line, level in self.duplicate_stmt:
            self.emit(line, level=level)
        self.emit("")
        for line, level in self.duplicate_expr:
            self.emit(line, level=level)
        self.emit("")
        for line, level in self.duplicate_ttype:
            self.emit(line, level=level)
        self.emit("")
        # &StructType::duplicate_X has the type of a pointer to a member of
        # this class unless StructType declares its own duplicate_X.
        self.emit("    // Whether StructType overrides the copy of a type node, or of an")
        self.emit("    // integer constant (which an interned type may hold): then")
        self.emit("    // duplicate_ttype() copies interned types too.")
        self.emit("    static constexpr bool rewrites_types() {")
        conds = ["!std::is_same_v<decltype(&StructType::duplicate_%s), "
            "decltype(&BaseExprStmtDuplicator::duplicate_%s)>" % (n, n)
            for n in self.ttype_names + ["IntegerConstant"]]
        self.emit("        return " + "\n            || ".join(conds) + ";")
        self.emit("    }")
        self.emit("")
        for line, level in self.duplicate_case_stmt:
            self.emit(line, level=level)
        for line, level in self.duplicate_type_stmt:
            self.emit(line, level=level)
        self.duplicate_omp_clause.append(("    default: {", 2))
        self.duplicate_omp_clause.append(('    LCOMPILERS_ASSERT_MSG(false, "Duplication of " + std::to_string(x->type) + " OpenMP clause is not supported yet.");', 3))
        self.duplicate_omp_clause.append(("    }", 2))
        self.duplicate_omp_clause.append(("    }", 1))
        self.duplicate_omp_clause.append(("", 0))
        self.duplicate_omp_clause.append(("    return nullptr;", 1))
        self.duplicate_omp_clause.append(("    }", 0))

        for line, level in self.duplicate_rank_stmt:
            self.emit(line, level=level)
        for line, level in self.duplicate_omp_clause:
            self.emit(line, level=level)
        self.emit("")
        self.emit("};")

    def visitType(self, tp):
        if not (isinstance(tp.value, asdl.Sum) and
                is_simple_sum(tp.value)):
            super(ExprStmtDuplicatorVisitor, self).visitType(tp, tp.name)

    def visitSum(self, sum, *args):
        self.is_stmt = args[0] == 'stmt'
        self.is_expr = args[0] == 'expr'
        self.is_ttype = args[0] == "ttype"
        self.is_case_stmt = args[0] == 'case_stmt'
        self.is_type_stmt = args[0] == 'type_stmt'
        self.is_rank_stmt = args[0] == 'rank_stmt'
        self.is_omp_clause = args[0] == 'omp_clause'
        if (self.is_stmt or self.is_expr or self.is_case_stmt or
                self.is_type_stmt or self.is_rank_stmt or self.is_ttype or
                self.is_omp_clause):
            for tp in sum.types:
                self.visit(tp, *args)

    def visitProduct(self, prod, name):
        pass

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields)

    def make_visitor(self, name, fields):
        self.emit("")
        self.emit("ASR::asr_t* duplicate_%s(%s_t* x) {" % (name, name), 1)
        arguments = ["al", "x->base.base.loc"]
        for field in fields:
            ret_value = self.visitField(field)
            for node_arg in ret_value:
                arguments.append(node_arg)
        node_arg_str = ', '.join(arguments)
        self.emit("return make_%s_t(%s);" %(name, node_arg_str), 2)
        if self.is_stmt:
            self.duplicate_stmt.append(("    case ASR::stmtType::%s: {" % name, 2))
            if name == "SubroutineCall":
                self.duplicate_stmt.append(("    if( !allow_procedure_calls ) {", 3))
                self.duplicate_stmt.append(("    success = false;", 4))
                self.duplicate_stmt.append(("    return nullptr;", 4))
                self.duplicate_stmt.append(("    }", 3))
            self.duplicate_stmt.append(("    return down_cast<ASR::stmt_t>(self().duplicate_%s(down_cast<ASR::%s_t>(x)));" % (name, name), 3))
            self.duplicate_stmt.append(("    }", 2))
        elif self.is_expr:
            self.duplicate_expr.append(("    case ASR::exprType::%s: {" % name, 2))
            if name == "FunctionCall":
                self.duplicate_expr.append(("    if( !allow_procedure_calls ) {", 3))
                self.duplicate_expr.append(("    success = false;", 4))
                self.duplicate_expr.append(("    return nullptr;", 4))
                self.duplicate_expr.append(("    }", 3))
            elif name == "ArrayReshape":
                self.duplicate_expr.append(("    if( !allow_reshape ) {", 3))
                self.duplicate_expr.append(("    success = false;", 4))
                self.duplicate_expr.append(("    return nullptr;", 4))
                self.duplicate_expr.append(("    }", 3))
            self.duplicate_expr.append(("    return down_cast<ASR::expr_t>(self().duplicate_%s(down_cast<ASR::%s_t>(x)));" % (name, name), 3))
            self.duplicate_expr.append(("    }", 2))
        elif self.is_ttype:
            self.ttype_names.append(name)
            self.duplicate_ttype.append(("    case ASR::ttypeType::%s: {" % name, 2))
            self.duplicate_ttype.append(("    return down_cast<ASR::ttype_t>(self().duplicate_%s(down_cast<ASR::%s_t>(x)));" % (name, name), 3))
            self.duplicate_ttype.append(("    }", 2))
        elif self.is_case_stmt:
            self.duplicate_case_stmt.append(("    case ASR::case_stmtType::%s: {" % name, 2))
            self.duplicate_case_stmt.append(("    return down_cast<ASR::case_stmt_t>(self().duplicate_%s(down_cast<ASR::%s_t>(x)));" % (name, name), 3))
            self.duplicate_case_stmt.append(("    }", 2))
        elif self.is_type_stmt:
            self.duplicate_type_stmt.append(("    case ASR::type_stmtType::%s: {" % name, 2))
            self.duplicate_type_stmt.append(("    return down_cast<ASR::type_stmt_t>(self().duplicate_%s(down_cast<ASR::%s_t>(x)));" % (name, name), 3))
            self.duplicate_type_stmt.append(("    }", 2))
        elif self.is_rank_stmt:
            self.duplicate_rank_stmt.append(("    case ASR::rank_stmtType::%s: {" % name, 2))
            self.duplicate_rank_stmt.append(("    return down_cast<ASR::rank_stmt_t>(self().duplicate_%s(down_cast<ASR::%s_t>(x)));" % (name, name), 3))
            self.duplicate_rank_stmt.append(("    }", 2))
        elif self.is_omp_clause:
            self.duplicate_omp_clause.append(("    case ASR::omp_clauseType::%s: {" % name, 2))
            self.duplicate_omp_clause.append(("    return down_cast<ASR::omp_clause_t>(self().duplicate_%s(down_cast<ASR::%s_t>(x)));" % (name, name), 3))
            self.duplicate_omp_clause.append(("    }", 2))
        self.emit("}", 1)
        self.emit("")

    def visitField(self, field):
        arguments = None
        if (field.type == "expr" or
            field.type == "stmt" or
            field.type == "symbol" or
            field.type == "call_arg" or
            field.type == "do_loop_head" or
            field.type == "array_index" or
            field.type == "array_extent_check" or
            field.type == "alloc_arg" or
            field.type == "reduction_expr" or
            field.type == "case_stmt" or
            field.type == "type_stmt" or
            field.type == "rank_stmt" or
            field.type == "omp_clause" or
            field.type == "ttype" or
            field.type == "dimension" or
            field.type == "dtio_binding"):
            level = 2
            if field.seq:
                pointer_char = ''
                if (field.type != "call_arg" and
                    field.type != "array_index" and
                    field.type != "array_extent_check" and
                    field.type != "alloc_arg" and
                    field.type != "reduction_expr" and
                    field.type != "dimension" and
                    field.type != "dtio_binding" and
                    field.type != "do_loop_head"):
                    pointer_char = '*'
                self.emit("Vec<%s_t%s> m_%s;" % (field.type, pointer_char, field.name), level)
                self.emit("m_%s.reserve(al, x->n_%s);" % (field.name, field.name), level)
                self.emit("for (size_t i = 0; i < x->n_%s; i++) {" % field.name, level)
                if field.type == "symbol":
                    self.emit("    m_%s.push_back(al, x->m_%s[i]);" % (field.name, field.name), level)
                elif field.type == "call_arg":
                    self.emit("    ASR::call_arg_t call_arg_copy;", level)
                    self.emit("    call_arg_copy.loc = x->m_%s[i].loc;"%(field.name), level)
                    self.emit("    call_arg_copy.m_value = self().duplicate_expr(x->m_%s[i].m_value);"%(field.name), level)
                    self.emit("    call_arg_copy.m_by_reference = x->m_%s[i].m_by_reference;"%(field.name), level)
                    self.emit("    m_%s.push_back(al, call_arg_copy);"%(field.name), level)
                elif field.type == "alloc_arg":
                    self.emit("    ASR::alloc_arg_t alloc_arg_copy;", level)
                    self.emit("    alloc_arg_copy.loc = x->m_%s[i].loc;"%(field.name), level)
                    self.emit("    alloc_arg_copy.m_sym_subclass = x->m_%s[i].m_sym_subclass;"%(field.name), level)
                    self.emit("    alloc_arg_copy.m_a = self().duplicate_expr(x->m_%s[i].m_a);"%(field.name), level)
                    self.emit("    alloc_arg_copy.m_len_expr = self().duplicate_expr(x->m_%s[i].m_len_expr);"%(field.name), level)
                    self.emit("    alloc_arg_copy.m_type = self().duplicate_ttype(x->m_%s[i].m_type);"%(field.name), level)
                    self.emit("    alloc_arg_copy.n_dims = x->m_%s[i].n_dims;"%(field.name), level)
                    self.emit("    Vec<ASR::dimension_t> dims_copy;", level)
                    self.emit("    dims_copy.reserve(al, alloc_arg_copy.n_dims);", level)
                    self.emit("    for (size_t j = 0; j < alloc_arg_copy.n_dims; j++) {", level)
                    self.emit("    ASR::dimension_t dim_copy;", level + 1)
                    self.emit("    dim_copy.loc = x->m_%s[i].m_dims[j].loc;"%(field.name), level + 1)
                    self.emit("    dim_copy.m_start = self().duplicate_expr(x->m_%s[i].m_dims[j].m_start);"%(field.name), level + 1)
                    self.emit("    dim_copy.m_length = self().duplicate_expr(x->m_%s[i].m_dims[j].m_length);"%(field.name), level + 1)
                    self.emit("    dims_copy.push_back(al, dim_copy);", level + 1)
                    self.emit("    }", level)
                    self.emit("    alloc_arg_copy.m_dims = dims_copy.p;", level)
                    self.emit("    alloc_arg_copy.n_codims = x->m_%s[i].n_codims;"%(field.name), level)
                    self.emit("    Vec<ASR::codimension_t> codims_copy;", level)
                    self.emit("    codims_copy.reserve(al, alloc_arg_copy.n_codims);", level)
                    self.emit("    for (size_t j = 0; j < alloc_arg_copy.n_codims; j++) {", level)
                    self.emit("    ASR::codimension_t codim_copy;", level + 1)
                    self.emit("    codim_copy.loc = x->m_%s[i].m_codims[j].loc;"%(field.name), level + 1)
                    self.emit("    codim_copy.m_start = self().duplicate_expr(x->m_%s[i].m_codims[j].m_start);"%(field.name), level + 1)
                    self.emit("    codim_copy.m_end = self().duplicate_expr(x->m_%s[i].m_codims[j].m_end);"%(field.name), level + 1)
                    self.emit("    codim_copy.m_end_star = x->m_%s[i].m_codims[j].m_end_star;"%(field.name), level + 1)
                    self.emit("    codims_copy.push_back(al, codim_copy);", level + 1)
                    self.emit("    }", level)
                    self.emit("    alloc_arg_copy.m_codims = codims_copy.p;", level)
                    self.emit("    m_%s.push_back(al, alloc_arg_copy);"%(field.name), level)
                elif field.type == "reduction_expr":
                    self.emit("    ASR::reduction_expr_t reduction_copy;", level)
                    self.emit("    reduction_copy.loc = x->m_%s[i].loc;"%(field.name), level)
                    self.emit("    reduction_copy.m_op = x->m_%s[i].m_op;"%(field.name), level)
                    self.emit("    reduction_copy.m_arg = self().duplicate_expr(x->m_%s[i].m_arg);"%(field.name), level)
                    self.emit("    m_%s.push_back(al, reduction_copy);"%(field.name), level)
                elif field.type == "array_index":
                    self.emit("    ASR::array_index_t array_index_copy;", level)
                    self.emit("    array_index_copy.loc = x->m_%s[i].loc;"%(field.name), level)
                    self.emit("    array_index_copy.m_left = duplicate_expr(x->m_%s[i].m_left);"%(field.name), level)
                    self.emit("    array_index_copy.m_right = duplicate_expr(x->m_%s[i].m_right);"%(field.name), level)
                    self.emit("    array_index_copy.m_step = duplicate_expr(x->m_%s[i].m_step);"%(field.name), level)
                    self.emit("    m_%s.push_back(al, array_index_copy);"%(field.name), level)
                elif field.type == "array_extent_check":
                    self.emit("    ASR::array_extent_check_t check_copy = x->m_%s[i];"%(field.name), level)
                    self.emit("    check_copy.m_left_extent = self().duplicate_expr(x->m_%s[i].m_left_extent);"%(field.name), level)
                    self.emit("    check_copy.m_right_extent = self().duplicate_expr(x->m_%s[i].m_right_extent);"%(field.name), level)
                    self.emit("    m_%s.push_back(al, check_copy);"%(field.name), level)
                elif field.type == "dtio_binding":
                    self.emit("    m_%s.push_back(al, x->m_%s[i]);"%(field.name, field.name), level)
                elif field.type == "dimension":
                    self.emit("    ASR::dimension_t dim_copy;", level)
                    self.emit("    dim_copy.loc = x->m_%s[i].loc;"%(field.name), level)
                    self.emit("    dim_copy.m_start = self().duplicate_expr(x->m_%s[i].m_start);"%(field.name), level)
                    self.emit("    dim_copy.m_length = self().duplicate_expr(x->m_%s[i].m_length);"%(field.name), level)
                    self.emit("    m_%s.push_back(al, dim_copy);" % (field.name), level)
                elif field.type == "do_loop_head":
                    self.emit("    ASR::do_loop_head_t head;", level)
                    self.emit("    head.loc = x->m_head[i].loc;", level)
                    self.emit("    head.m_v = duplicate_expr(x->m_head[i].m_v);", level)
                    self.emit("    head.m_start = duplicate_expr(x->m_head[i].m_start);", level)
                    self.emit("    head.m_end = duplicate_expr(x->m_head[i].m_end);", level)
                    self.emit("    head.m_increment = duplicate_expr(x->m_head[i].m_increment);", level)
                    self.emit("    m_%s.push_back(al, head);" % (field.name), level)
                else:
                    self.emit("    m_%s.push_back(al, self().duplicate_%s(x->m_%s[i]));" % (field.name, field.type, field.name), level)
                self.emit("}", level)
                arguments = ("m_" + field.name + ".p", "x->n_" + field.name)
            else:
                if field.type == "symbol":
                    self.emit("%s_t* m_%s = x->m_%s;" % (field.type, field.name, field.name), level)
                elif field.type == "do_loop_head":
                    self.emit("ASR::do_loop_head_t m_head;", level)
                    self.emit("m_head.loc = x->m_head.loc;", level)
                    self.emit("m_head.m_v = duplicate_expr(x->m_head.m_v);", level)
                    self.emit("m_head.m_start = duplicate_expr(x->m_head.m_start);", level)
                    self.emit("m_head.m_end = duplicate_expr(x->m_head.m_end);", level)
                    self.emit("m_head.m_increment = duplicate_expr(x->m_head.m_increment);", level)
                elif field.type == "array_index":
                    self.emit("ASR::array_index_t m_%s;"%(field.name), level)
                    self.emit("m_%s.loc = x->m_%s.loc;"%(field.name, field.name), level)
                    self.emit("m_%s.m_left = duplicate_expr(x->m_%s.m_left);"%(field.name, field.name), level)
                    self.emit("m_%s.m_right = duplicate_expr(x->m_%s.m_right);"%(field.name, field.name), level)
                    self.emit("m_%s.m_step = duplicate_expr(x->m_%s.m_step);"%(field.name, field.name), level)
                else:
                    self.emit("%s_t* m_%s = self().duplicate_%s(x->m_%s);" % (field.type, field.name, field.type, field.name), level)
                arguments = ("m_" + field.name, )
        else:
            if field.seq:
                arguments = ("x->m_" + field.name, "x->n_" + field.name)
            else:
                arguments = ("x->m_" + field.name, )
        return arguments

class ExprBaseReplacerVisitor(ASDLVisitor):

    def __init__(self, stream, data):
        self.replace_expr = []
        self.replace_ttype = []
        self.is_expr = False
        self.is_ttype = False
        self.is_product = False
        self.current_expr_copy_variable_count = 0
        super(ExprBaseReplacerVisitor, self).__init__(stream, data)

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Expression Replacer Base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class BaseExprReplacer {")
        self.emit("public:")
        self.emit("    bool call_replacer_on_value=true;")
        self.emit("    StructType& self() { return static_cast<StructType&>(*this); }")
        self.emit("")
        self.emit("    ASR::expr_t** current_expr;")
        self.emit("")
        self.emit("    BaseExprReplacer() : current_expr(nullptr) {}")
        self.emit("")

        self.replace_expr.append(("    void replace_expr(ASR::expr_t* x) {", 0))
        self.replace_expr.append(("    if( !x ) {", 1))
        self.replace_expr.append(("    return ;", 2))
        self.replace_expr.append(("    }", 1))
        self.replace_expr.append(("", 0))
        self.replace_expr.append(("    switch(x->type) {", 1))

        self.replace_ttype.append(("    void replace_ttype(ASR::ttype_t* x) {", 0))
        # An interned type holds only constants and is shared, so there is
        # nothing in it to replace, and it must not be changed in place.
        self.replace_ttype.append(("    if( !x || x->intern_id != 0 ) {", 1))
        self.replace_ttype.append(("    return ;", 2))
        self.replace_ttype.append(("    }", 1))
        self.replace_ttype.append(("", 0))
        self.replace_ttype.append(("    switch(x->type) {", 1))

        super(ExprBaseReplacerVisitor, self).visitModule(mod)

        self.replace_expr.append(("    default: {", 2))
        self.replace_expr.append(('    LCOMPILERS_ASSERT_MSG(false, "Replacement in  " + std::to_string(x->type) + " expression is not supported yet.");', 3))
        self.replace_expr.append(("    }", 2))
        self.replace_expr.append(("    }", 1))
        self.replace_expr.append(("", 0))
        self.replace_expr.append(("    }", 0))

        self.replace_ttype.append(("    default: {", 2))
        self.replace_ttype.append(('    LCOMPILERS_ASSERT_MSG(false, "Replacement in " + std::to_string(x->type) + " type is not supported yet.");', 3))
        self.replace_ttype.append(("    }", 2))
        self.replace_ttype.append(("    }", 1))
        self.replace_ttype.append(("", 0))
        self.replace_ttype.append(("    }", 0))
        for line, level in self.replace_expr:
            self.emit(line, level=level)
        for line, level in self.replace_ttype:
            self.emit(line, level=level)
        self.emit("")
        self.emit("};")

    def visitType(self, tp):
        if not (isinstance(tp.value, asdl.Sum) and
                is_simple_sum(tp.value)):
            super(ExprBaseReplacerVisitor, self).visitType(tp, tp.name)

    def visitSum(self, sum, *args):
        self.is_expr = args[0] == 'expr'
        self.is_ttype = args[0] == 'ttype'
        if self.is_expr or self.is_ttype:
            for tp in sum.types:
                self.visit(tp, *args)

    def visitProduct(self, prod, name):
        pass

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields)

    def make_visitor(self, name, fields):
        self.emit("")
        self.emit("void replace_%s(%s_t* x) {" % (name, name), 1)
        self.used = False
        emit_save_by_reference(self, name, "x->")
        for field in fields:
            self.visitField(field)
        emit_limit_by_reference(self, name, "x->")
        if not self.used:
            self.emit("if (x) { }", 2)

        if self.is_expr:
            self.replace_expr.append(("    case ASR::exprType::%s: {" % name, 2))
            self.replace_expr.append(("    self().replace_%s(down_cast<ASR::%s_t>(x));" % (name, name), 3))
            self.replace_expr.append(("    break;", 3))
            self.replace_expr.append(("    }", 2))
        elif self.is_ttype:
            self.replace_ttype.append(("    case ASR::ttypeType::%s: {" % name, 2))
            self.replace_ttype.append(("    self().replace_%s(down_cast<ASR::%s_t>(x));" % (name, name), 3))
            self.replace_ttype.append(("    break;", 3))
            self.replace_ttype.append(("    }", 2))
        self.emit("}", 1)
        self.emit("")

    def visitField(self, field):
        arguments = None
        if (field.type == "expr" or
            field.type == "symbol" or
            field.type == "call_arg" or
            field.type == "ttype" or
            field.type == "dimension" or
            field.type == "array_index"):
            level = 2
            if field.seq:
                self.used = True
                self.emit("for (size_t i = 0; i < x->n_%s; i++) {" % field.name, level)
                if field.type == "call_arg":
                    self.emit("    if (x->m_%s[i].m_value != nullptr) {" % (field.name), level)
                    self.emit("    ASR::expr_t** current_expr_copy_%d = current_expr;" % (self.current_expr_copy_variable_count), level + 1)
                    self.emit("    current_expr = &(x->m_%s[i].m_value);" % (field.name), level + 1)
                    self.emit("    ASR::expr_t* old_base = ASRUtils::get_designator_base(x->m_%s[i].m_value);"%(field.name), level + 1)
                    self.emit("    self().replace_expr(x->m_%s[i].m_value);"%(field.name), level + 1)
                    self.emit("    ASRUtils::update_by_reference(x->m_%s[i], old_base);"%(field.name), level + 1)
                    self.emit("    current_expr = current_expr_copy_%d;" % (self.current_expr_copy_variable_count), level + 1)
                    self.emit("    }", level)
                    self.current_expr_copy_variable_count += 1
                elif field.type == "array_index":
                    attrs = ["left", "right", "step"]
                    for attr in attrs:
                        self.emit("    if (x->m_%s[i].m_%s != nullptr) {" % (field.name, attr), level)
                        self.emit("    ASR::expr_t** current_expr_copy_%d = current_expr;" % (self.current_expr_copy_variable_count), level + 1)
                        self.emit("    current_expr = &(x->m_%s[i].m_%s);" % (field.name, attr), level + 1)
                        self.emit("    self().replace_expr(x->m_%s[i].m_%s);"%(field.name, attr), level + 1)
                        self.emit("    current_expr = current_expr_copy_%d;" % (self.current_expr_copy_variable_count), level + 1)
                        self.emit("    }", level)
                        self.current_expr_copy_variable_count += 1
                elif field.type == "dimension":
                    self.emit("    ASR::expr_t** current_expr_copy_%d = current_expr;" % (self.current_expr_copy_variable_count), level)
                    self.emit("    current_expr = &(x->m_%s[i].m_length);" % (field.name), level)
                    self.emit("    self().replace_expr(x->m_%s[i].m_length);"%(field.name), level)
                    self.emit("    current_expr = current_expr_copy_%d;" % (self.current_expr_copy_variable_count), level)
                    self.current_expr_copy_variable_count += 1
                    self.emit("    ASR::expr_t** current_expr_copy_%d = current_expr;" % (self.current_expr_copy_variable_count), level)
                    self.emit("    current_expr = &(x->m_%s[i].m_start);" % (field.name), level)
                    self.emit("    self().replace_expr(x->m_%s[i].m_start);"%(field.name), level)
                    self.emit("    current_expr = current_expr_copy_%d;" % (self.current_expr_copy_variable_count), level)
                elif field.type == "expr":
                    self.emit("    ASR::expr_t** current_expr_copy_%d = current_expr;" % (self.current_expr_copy_variable_count), level)
                    self.emit("    current_expr = &(x->m_%s[i]);" % (field.name), level)
                    self.emit("    self().replace_expr(x->m_%s[i]);"%(field.name), level)
                    self.emit("    current_expr = current_expr_copy_%d;" % (self.current_expr_copy_variable_count), level)
                    self.current_expr_copy_variable_count += 1
                elif field.type == "ttype":
                    self.emit("    self().replace_%s(x->m_%s[i]);" % (field.type, field.name), level)
                self.emit("}", level)
            else:
                if field.type != "symbol":
                    self.used = True
                    if field.type == "ttype":
                        self.emit("self().replace_%s(x->m_%s);" % (field.type, field.name), level)
                    else:
                        if field.type == "array_index":
                            attrs = ["left", "right", "step"]
                            for attr in attrs:
                                self.emit("if (x->m_%s.m_%s != nullptr) {" % (field.name, attr), level)
                                self.emit("ASR::expr_t** current_expr_copy_%d = current_expr;" % (self.current_expr_copy_variable_count), level + 1)
                                self.emit("current_expr = &(x->m_%s.m_%s);" % (field.name, attr), level + 1)
                                self.emit("self().replace_expr(x->m_%s.m_%s);"%(field.name, attr), level + 1)
                                self.emit("current_expr = current_expr_copy_%d;" % (self.current_expr_copy_variable_count), level + 1)
                                self.emit("}", level)
                                self.current_expr_copy_variable_count += 1
                        else:
                            one_or_zero = field.name == "value"
                            if field.name == "value" or field.name == "symbolic_value":
                                self.emit("if (call_replacer_on_value) {", level)
                            self.emit("ASR::expr_t** current_expr_copy_%d = current_expr;" % (self.current_expr_copy_variable_count), level + one_or_zero)
                            self.emit("current_expr = &(x->m_%s);" % (field.name), level + one_or_zero)
                            self.emit("self().replace_%s(x->m_%s);" % (field.type, field.name), level + one_or_zero)
                            self.emit("current_expr = current_expr_copy_%d;" % (self.current_expr_copy_variable_count), level + one_or_zero)
                            if field.name == "value" or field.name == "symbolic_value":
                                self.emit("}", level)
                            self.current_expr_copy_variable_count += 1

class StmtBaseReplacerVisitor(ASDLVisitor):

    def __init__(self, stream, data):
        self.replace_stmt = []
        self.is_stmt = False
        self.is_product = False
        super(StmtBaseReplacerVisitor, self).__init__(stream, data)

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Statement Replacer Base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class BaseStmtReplacer {")
        self.emit("public:")
        self.emit("    StructType& self() { return static_cast<StructType&>(*this); }")
        self.emit("")
        self.emit("    ASR::stmt_t** current_stmt;")
        self.emit("    ASR::stmt_t** current_stmt_copy;")
        self.emit("    bool has_replacement_happened;")
        self.emit("")
        self.emit("    BaseStmtReplacer() : current_stmt(nullptr), has_replacement_happened(false) {}")
        self.emit("")

        self.replace_stmt.append(("    void replace_stmt(ASR::stmt_t* x) {", 0))
        self.replace_stmt.append(("    if( !x ) {", 1))
        self.replace_stmt.append(("    return ;", 2))
        self.replace_stmt.append(("    }", 1))
        self.replace_stmt.append(("", 0))
        self.replace_stmt.append(("    switch(x->type) {", 1))

        super(StmtBaseReplacerVisitor, self).visitModule(mod)

        self.replace_stmt.append(("    default: {", 2))
        self.replace_stmt.append(('    LCOMPILERS_ASSERT_MSG(false, "Replacement of " + std::to_string(x->type) + " statement is not supported yet.");', 3))
        self.replace_stmt.append(("    }", 2))
        self.replace_stmt.append(("    }", 1))
        self.replace_stmt.append(("", 0))
        self.replace_stmt.append(("    }", 0))
        for line, level in self.replace_stmt:
            self.emit(line, level=level)
        self.emit("")
        self.emit("};")

    def visitType(self, tp):
        if not (isinstance(tp.value, asdl.Sum) and
                is_simple_sum(tp.value)):
            super(StmtBaseReplacerVisitor, self).visitType(tp, tp.name)

    def visitSum(self, sum, *args):
        self.is_stmt = args[0] == 'stmt'
        if self.is_stmt:
            for tp in sum.types:
                self.visit(tp, *args)

    def visitProduct(self, prod, name):
        pass

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields)

    def make_visitor(self, name, fields):
        self.emit("")
        self.emit("void replace_%s(%s_t* x) {" % (name, name), 1)
        self.used = False
        for field in fields:
            self.visitField(field)
        if not self.used:
            self.emit("if (x) { }", 2)

        if self.is_stmt:
            self.replace_stmt.append(("    case ASR::stmtType::%s: {" % name, 2))
            self.replace_stmt.append(("    self().replace_%s(down_cast<ASR::%s_t>(x));" % (name, name), 3))
            self.replace_stmt.append(("    break;", 3))
            self.replace_stmt.append(("    }", 2))
        self.emit("}", 1)
        self.emit("")

    def visitField(self, field):
        arguments = None
        if field.type == "stmt":
            level = 2
            if field.seq:
                self.used = True
                self.emit("for (size_t i = 0; i < x->n_%s; i++) {" % field.name, level)
                self.emit("    current_stmt_copy = current_stmt;", level)
                self.emit("    current_stmt = &(x->m_%s[i]);" % (field.name), level)
                self.emit("    self().replace_stmt(x->m_%s[i]);"%(field.name), level)
                self.emit("    current_stmt = current_stmt_copy;", level)
                self.emit("}", level)

class PickleVisitorVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Pickle Visitor base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class PickleBaseVisitor : public BaseVisitor<StructType>")
        self.emit("{")
        self.emit("private:")
        self.emit(  "StructType& self() { return static_cast<StructType&>(*this); }", 1)
        self.emit("public:")
        self.emit(  "std::string s, indented = \"\";", 1)
        self.emit(  "bool use_colors;", 1)
        self.emit(  "bool indent;", 1)
        self.emit(  "bool clojure;", 1)
        self.emit(  "int indent_level = 0, indent_spaces = 4;", 1)
        self.emit("public:")
        self.emit(  "PickleBaseVisitor() : use_colors(false), indent(false), clojure(false) { s.reserve(100000); }", 1)
        self.emit(  "void inc_indent() {", 1)
        self.emit(      "indent_level++;", 2)
        self.emit(      "indented = std::string(indent_level*indent_spaces, ' ');",2)
        self.emit(  "}",1)
        self.emit(  "void dec_indent() {", 1)
        self.emit(      "indent_level--;", 2)
        self.emit(      "LCOMPILERS_ASSERT(indent_level >= 0);", 2)
        self.emit(      "indented = std::string(indent_level*indent_spaces, ' ');",2)
        self.emit(  "}",1)
        # Helper to make symbols clojure compatible
        self.emit(  "std::string make_sym_clojure_compatible(std::string name) {", 1)
        self.emit(      "for (size_t i = 0; i < name.size(); i++) {", 2)
        self.emit(      "    if (name[i] == '@') name[i] = '/';", 3)
        self.emit(      "}", 2)
        self.emit(      "return name;", 2)
        self.emit(  "}", 1)
        self.mod = mod
        super(PickleVisitorVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        super(PickleVisitorVisitor, self).visitType(tp, tp.name)

    def visitSum(self, sum, *args):
        assert isinstance(sum, asdl.Sum)
        if is_simple_sum(sum):
            name = args[0] + "Type"
            self.make_simple_sum_visitor(name, sum.types)
        else:
            for tp in sum.types:
                self.visit(tp, *args)

    def visitProduct(self, prod, name):
        self.make_visitor(name, prod.fields, False)

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields, True)

    def make_visitor(self, name, fields, cons):
        self.emit("void visit_%s(const %s_t &x) {" % (name, name), 1)
        self.emit(      's.append("(");', 2)

        # For ASR
        symbol = [
            "Integer",
            "Real",
            "Complex",
            "String",
            "Logical",
            "Var",
        ]

        if cons:
            self.emit(    'if (use_colors) {', 2)
            self.emit(        's.append(color(style::bold));', 3)
            self.emit(        's.append(color(fg::magenta));', 3)
            self.emit(    '}', 2)
            self.emit(    's.append("%s");' % name, 2)
            self.emit(    'if (use_colors) {', 2)
            self.emit(        's.append(color(fg::reset));', 3)
            self.emit(        's.append(color(style::reset));', 3)
            self.emit(    '}', 2)
            if len(fields) > 0:
                if name not in symbol:
                    self.emit(    'if(indent) {', 2)
                    self.emit(        'inc_indent();', 3)
                    self.emit(        's.append("\\n" + indented);', 3)
                    self.emit(    '} else {', 2)
                    self.emit(        's.append(" ");', 3)
                    self.emit(    '}', 2)
                else:
                    self.emit(    's.append(" ");', 2)
        self.used = False
        if any(f.opt and f.type in products for f in fields):
            self.emit("bool first_field = true;", 2)
            for field in fields:
                if field.type == "location":
                    continue
                optional = field.opt and field.type in products
                if optional:
                    self.emit("if (x.m_%s) {" % field.name, 2)
                self.emit("if (!first_field) {", 2)
                self.emit('if (indent) s.append("\\n" + indented);', 3)
                self.emit('else s.append(" ");', 3)
                self.emit("}", 2)
                self.visitField(field, cons)
                self.emit("first_field = false;", 2)
                if optional:
                    self.emit("}", 2)
        else:
            for n, field in enumerate(fields):
                if field.type == "location":
                    continue
                self.visitField(field, cons)
                if n < len(fields) - 1 and field.type != "void" and fields[n+1].type != "location":
                    if name not in symbol:
                        self.emit(    'if(indent) s.append("\\n" + indented);', 2)
                        self.emit(    'else s.append(" ");', 2)
                    else:
                        self.emit(    's.append(" ");', 2)
        if name not in symbol and cons and len(fields) > 0:
            self.emit(    'if(indent) {', 2)
            self.emit(        'dec_indent();', 3)
            self.emit(        's.append("\\n" + indented);', 3)
            self.emit(    '}', 2)
        self.emit(    's.append(")");', 2)
        if not self.used:
            # Note: a better solution would be to change `&x` to `& /* x */`
            # above, but we would need to change emit to return a string.
            self.emit("(void)x; // Suppress unused warning", 2)
        self.emit("}", 1)

    def make_simple_sum_visitor(self, name, types):
        self.emit("void visit_%s(const %s &x) {" % (name, name), 1)
        self.emit(    'if (use_colors) {', 2)
        self.emit(        's.append(color(style::bold));', 3)
        self.emit(        's.append(color(fg::green));', 3)
        self.emit(    '}', 2)
        self.emit(    'switch (x) {', 2)
        for tp in types:
            self.emit(    'case (%s::%s) : {' % (name, tp.name), 3)
            self.emit(      's.append("%s");' % (tp.name), 4)
            self.emit(     ' break; }',3)
        self.emit(    '}', 2)
        self.emit(    'if (use_colors) {', 2)
        self.emit(        's.append(color(fg::reset));', 3)
        self.emit(        's.append(color(style::reset));', 3)
        self.emit(    '}', 2)
        self.emit("}", 1)

    def visitField(self, field, cons):
        if (field.type not in asdl.builtin_types and
            field.type not in self.data.simple_types):
            self.used = True
            level = 2
            if field.type in products:
                if field.opt:
                    template = "self().visit_%s(*x.m_%s);" % (field.type, field.name)
                else:
                    template = "self().visit_%s(x.m_%s);" % (field.type, field.name)
            else:
                template = "self().visit_%s(*x.m_%s);" % (field.type, field.name)
            if field.seq:
                self.emit('s.append("[");', level)
                self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                if field.type in sums:
                    self.emit("self().visit_%s(*x.m_%s[i]);" % (field.type, field.name), level+1)
                else:
                    self.emit("self().visit_%s(x.m_%s[i]);" % (field.type, field.name), level+1)
                self.emit('    if (i < x.n_%s-1) {' % (field.name), level)
                self.emit('        if (indent) s.append("\\n" + indented);', level)
                self.emit('        else s.append(" ");', level)
                self.emit('    };', level)
                self.emit("}", level)
                self.emit('s.append("]");', level)
            elif field.opt:
                self.emit("if (x.m_%s) {" % field.name, 2)
                self.emit(template, 3)
                self.emit("} else {", 2)
                self.emit(    's.append("()");', 3)
                self.emit("}", 2)
            else:
                self.emit(template, level)
        else:
            if field.type == "identifier":
                if field.seq:
                    assert not field.opt
                    level = 2
                    self.emit('s.append("[");', level)
                    self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                    self.emit("    if (clojure) {", level)
                    self.emit("        s.append(self().make_sym_clojure_compatible(x.m_%s[i]));" % (field.name), level)
                    self.emit("    } else {", level)
                    self.emit("        s.append(x.m_%s[i]);" % (field.name), level)
                    self.emit("    }", level)
                    self.emit('    if (i < x.n_%s-1) {' % (field.name), level)
                    self.emit('        if (indent) s.append("\\n" + indented);', level)
                    self.emit('        else s.append(" ");', level)
                    self.emit('    };', level)
                    self.emit("}", level)
                    self.emit('s.append("]");', level)
                else:
                    if field.opt:
                        self.emit("if (x.m_%s) {" % field.name, 2)
                        self.emit(    "if (clojure) {", 3)
                        self.emit(        's.append(self().make_sym_clojure_compatible(x.m_%s));' % field.name, 4)
                        self.emit(    "} else {", 3)
                        self.emit(        's.append(x.m_%s);' % field.name, 4)
                        self.emit(    "}", 3)
                        self.emit("} else {", 2)
                        self.emit(    's.append("()");', 3)
                        self.emit("}", 2)
                    else:
                        self.emit('if (clojure) {', 2)
                        self.emit(    's.append(self().make_sym_clojure_compatible(x.m_%s));' % field.name, 3)
                        self.emit('} else {', 2)
                        self.emit(    's.append(x.m_%s);' % field.name, 3)
                        self.emit('}', 2)
            elif field.type == "node":
                assert not field.opt
                assert field.seq
                level = 2
                self.emit('s.append("[");', level)
                self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                mod_name = self.mod.name.lower()
                self.emit("    self().visit_%s(*x.m_%s[i]);" % (mod_name, field.name), level)
                self.emit('    if (i < x.n_%s-1) {' % (field.name), level)
                self.emit('        if (indent) s.append("\\n" + indented);', level)
                self.emit('        else s.append(" ");', level)
                self.emit('    };', level)
                self.emit("}", level)
                self.emit('s.append("]");', level)
            elif field.type == "symbol_table":
                assert not field.opt
                assert not field.seq
                if field.name == "parent_symtab":
                    level = 2
                    self.emit('s.append(x.m_%s->get_counter());' % field.name, level)
                else:
                    level = 2
                    self.emit(      's.append("(");', level)
                    self.emit('if (use_colors) {', level)
                    self.emit(    's.append(color(fg::yellow));', level+1)
                    self.emit('}', level)
                    self.emit('s.append("SymbolTable");', level)
                    self.emit('if (use_colors) {', level)
                    self.emit(    's.append(color(fg::reset));', level+1)
                    self.emit('}', level)
                    self.emit('if(indent) {', level)
                    self.emit('    inc_indent();', level)
                    self.emit('    s.append("\\n" + indented);', level)
                    self.emit('} else {', level)
                    self.emit('    s.append(" ");', level)
                    self.emit('}', level)
                    self.emit('s.append(x.m_%s->get_counter());' % field.name, level)
                    self.emit('if(indent) s.append("\\n" + indented);', level)
                    self.emit('else s.append(" ");', level)
                    self.emit(      's.append("{");', level)
                    self.emit('if(indent) {', level)
                    self.emit('    inc_indent();', level)
                    self.emit('    s.append("\\n" + indented);', level)
                    self.emit('}', level)
                    self.emit('{', level)
                    self.emit('    size_t i = 0;', level)
                    self.emit('    for (auto &a : x.m_%s->get_scope()) {' % field.name, level)
                    self.emit('        if (clojure) {', level)
                    self.emit('            s.append(":" + self().make_sym_clojure_compatible(a.first));', level)
                    self.emit('        } else {', level)
                    self.emit('            s.append(a.first + ":");', level)
                    self.emit('        }', level)
                    self.emit('        if(indent) {', level)
                    self.emit('            inc_indent();', level)
                    self.emit('            s.append("\\n" + indented);', level)
                    self.emit('        } else {', level)
                    self.emit('            s.append(" ");', level)
                    self.emit('        }', level)
                    self.emit('        this->visit_symbol(*a.second);', level)
                    self.emit('        if(indent) dec_indent();', level)
                    self.emit('        if (i < x.m_%s->get_scope().size()-1) {' % field.name, level)
                    self.emit('            s.append(",");', level)
                    self.emit('            if(indent) s.append("\\n" + indented);', level)
                    self.emit('            else s.append(" ");', level)
                    self.emit('        }', level)
                    self.emit('        i++;', level)
                    self.emit('    }', level)
                    self.emit('}', level)
                    self.emit('if(indent) {', level)
                    self.emit(    'dec_indent();', level+1)
                    self.emit(    's.append("\\n" + indented);', level+1)
                    self.emit('}', level)
                    self.emit('s.append("})");', level)
                    self.emit('if(indent) dec_indent();', level)
            elif field.type == "string" and not field.seq:
                if field.opt:
                    self.emit("if (x.m_%s) {" % field.name, 2)
                    self.emit(    's.append("\\"" + str_escape_c(x.m_%s) + "\\"");' % field.name, 3)
                    self.emit("} else {", 2)
                    self.emit(    's.append("()");', 3)
                    self.emit("}", 2)
                else:
                    self.emit('s.append("\\"" + str_escape_c(x.m_%s) + "\\"");' % field.name, 2)
            elif field.type == "int" and not field.seq:
                if field.opt:
                    self.emit("if (x.m_%s) {" % field.name, 2)
                    self.emit(    's.append(std::to_string(x.m_%s));' % field.name, 3)
                    self.emit("} else {", 2)
                    self.emit(    's.append("()");', 3)
                    self.emit("}", 2)
                else:
                    if field.name == "intrinsic_id" or field.name == "inquiry_id":
                        self.emit('s.append(self().convert_intrinsic_id(x.m_%s));' % field.name, 2)
                    elif field.name == "impure_intrinsic_id":
                        self.emit('s.append(self().convert_impure_intrinsic_id(x.m_%s));' % field.name, 2)
                    elif field.name == "sub_intrinsic_id":
                        self.emit('s.append(self().convert_sub_intrinsic_id(x.m_%s));' % field.name, 2)
                    elif field.name == "arr_intrinsic_id":
                        self.emit('s.append(self().convert_array_intrinsic_id(x.m_%s));' % field.name, 2)
                    else:
                        self.emit('s.append(std::to_string(x.m_%s));' % field.name, 2)
            elif field.type == "float" and not field.seq and not field.opt:
                self.emit('s.append(std::to_string(x.m_%s));' % field.name, 2)
            elif field.type == "bool" and not field.seq and not field.opt:
                self.emit("if (x.m_%s) {" % field.name, 2)
                self.emit(    's.append(".true.");', 3)
                self.emit("} else {", 2)
                self.emit(    's.append(".false.");', 3)
                self.emit("}", 2)
            elif field.type in self.data.simple_types:
                if field.opt:
                    self.emit('s.append("Unimplementedopt");', 2)
                else:
                    self.emit('visit_%sType(x.m_%s);' \
                            % (field.type, field.name), 2)
            elif field.type == "void":
                # just skip void fields
                pass
            else:
                self.emit('s.append("Unimplemented' + field.type + '");', 2)

class JsonVisitorVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Json Visitor base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class JsonBaseVisitor : public BaseVisitor<StructType>")
        self.emit("{")
        self.emit("private:")
        self.emit(  "StructType& self() { return static_cast<StructType&>(*this); }", 1)
        self.emit("public:")
        self.emit(  "std::string s, indtd = \"\";", 1)
        self.emit(  "bool no_loc = false;", 1)
        self.emit(  "int indent_level = 0, indent_spaces = 4;", 1)
        # Storing a reference to LocationManager like this isn't ideal.
        # One must make sure JsonBaseVisitor isn't reused in a case where AST/ASR has changed
        # but lm wasn't updated correspondingly.
        # If LocationManager becomes needed in any of the other visitors, it should be
        # passed by reference into all the visit functions instead of storing the reference here.
        self.emit(  "LocationManager &lm;", 1)
        self.emit("public:")
        self.emit(  "JsonBaseVisitor(LocationManager &lmref) : lm(lmref) {", 1);
        self.emit(     "s.reserve(100000);", 2)
        self.emit(  "}", 1)
        self.emit(  "void inc_indent() {", 1)
        self.emit(      "indent_level++;", 2)
        self.emit(      "indtd = std::string(indent_level*indent_spaces, ' ');",2)
        self.emit(  "}",1)
        self.emit(  "void dec_indent() {", 1)
        self.emit(      "indent_level--;", 2)
        self.emit(      "LCOMPILERS_ASSERT(indent_level >= 0);", 2)
        self.emit(      "indtd = std::string(indent_level*indent_spaces, ' ');",2)
        self.emit(  "}",1)
        self.emit(  "void append_location(std::string &s, uint32_t first, uint32_t last) {", 1)
        self.emit(      'if (no_loc) return;', 2)
        self.emit(      's.append(",\\n" + indtd);', 2)
        self.emit(      's.append("\\"loc\\": {");', 2)
        self.emit(      'inc_indent();', 2)
        self.emit(      's.append("\\n" + indtd);', 2)
        self.emit(      's.append("\\"first\\": " + std::to_string(first));', 2)
        self.emit(      's.append(",\\n" + indtd);', 2)
        self.emit(      's.append("\\"last\\": " + std::to_string(last));', 2)
        self.emit(      '')
        self.emit(      'uint32_t first_line = 0, first_col = 0;', 2)
        self.emit(      'std::string first_filename;', 2)
        self.emit(      'uint32_t last_line = 0, last_col = 0;', 2)
        self.emit(      'std::string last_filename;', 2)
        self.emit(      '')
        self.emit(      'lm.output_pos_to_linecol(first, false, first_line, first_col, first_filename);', 2)
        self.emit(      'lm.output_pos_to_linecol(last, true, last_line, last_col, last_filename);', 2)
        self.emit(      '')
        self.emit(      's.append(",\\n" + indtd);', 2)
        self.emit(      's.append("\\"first_filename\\": \\"" + first_filename + "\\"");', 2)
        self.emit(      's.append(",\\n" + indtd);', 2)
        self.emit(      's.append("\\"first_line\\": " + std::to_string(first_line));', 2)
        self.emit(      's.append(",\\n" + indtd);', 2)
        self.emit(      's.append("\\"first_column\\": " + std::to_string(first_col));', 2)
        self.emit(      's.append(",\\n" + indtd);', 2)
        self.emit(      's.append("\\"last_filename\\": \\"" + last_filename + "\\"");', 2)
        self.emit(      's.append(",\\n" + indtd);', 2)
        self.emit(      's.append("\\"last_line\\": " + std::to_string(last_line));', 2)
        self.emit(      's.append(",\\n" + indtd);', 2)
        self.emit(      's.append("\\"last_column\\": " + std::to_string(last_col));', 2)
        self.emit(      '')
        self.emit(      'dec_indent();', 2)
        self.emit(      's.append("\\n" + indtd);', 2)
        self.emit(      's.append("}");', 2)
        self.emit(  '}', 1)

        self.mod = mod
        super(JsonVisitorVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        super(JsonVisitorVisitor, self).visitType(tp, tp.name)

    def visitSum(self, sum, *args):
        assert isinstance(sum, asdl.Sum)
        if is_simple_sum(sum):
            name = args[0] + "Type"
            self.make_simple_sum_visitor(name, sum.types)
        else:
            for tp in sum.types:
                self.visit(tp, *args)

    def visitProduct(self, prod, name):
        self.make_visitor(name, prod.fields, False)

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields, True)

    def make_visitor(self, name, fields, cons):
        self.emit("void visit_%s(const %s_t &x) {" % (name, name), 1)
        self.emit(    's.append("{");', 2)
        self.emit(    'inc_indent(); s.append("\\n" + indtd);', 2)
        self.emit(    's.append("\\"node\\": \\"%s\\"");' % name, 2)
        self.emit(    's.append(",\\n" + indtd);', 2)
        self.emit(    's.append("\\"fields\\": {");', 2)
        if len(fields) > 0:
            self.emit('inc_indent(); s.append("\\n" + indtd);', 2)
            if any(f.opt and f.type in products for f in fields):
                self.emit("bool first_field = true;", 2)
                for field in fields:
                    if field.type == "location":
                        continue
                    optional = field.opt and field.type in products
                    if optional:
                        self.emit("if (x.m_%s) {" % field.name, 2)
                    self.emit('if (!first_field) s.append(",\\n" + indtd);', 2)
                    self.visitField(field, cons)
                    self.emit("first_field = false;", 2)
                    if optional:
                        self.emit("}", 2)
            else:
                for n, field in enumerate(fields):
                    if field.type == "location":
                        continue
                    self.visitField(field, cons)
                    if n < len(fields) - 1 and fields[n+1].type!="location":
                        self.emit('s.append(",\\n" + indtd);', 2)
            self.emit('dec_indent(); s.append("\\n" + indtd);', 2)
        self.emit(    's.append("}");', 2)
        if name in products:
            self.emit(    'append_location(s, x.loc.first, x.loc.last);', 2)
        else:
            self.emit(    'append_location(s, x.base.base.loc.first, x.base.base.loc.last);', 2)

        self.emit(    'dec_indent(); s.append("\\n" + indtd);', 2)
        self.emit(    's.append("}");', 2)
        self.emit(    '(void)x; // Suppress unused warning', 2)
        self.emit("}", 1)

    def make_simple_sum_visitor(self, name, types):
        self.emit("void visit_%s(const %s &x) {" % (name, name), 1)
        self.emit(    'switch (x) {', 2)
        for tp in types:
            self.emit(    'case (%s::%s) : {' % (name, tp.name), 3)
            self.emit(      's.append("\\"%s\\"");' % (tp.name), 4)
            self.emit(     ' break; }',3)
        self.emit(    '}', 2)
        self.emit("}", 1)

    def visitField(self, field, cons):
        self.emit('s.append("\\"%s\\": ");' % field.name, 2)
        if (field.type not in asdl.builtin_types and
            field.type not in self.data.simple_types):
            self.used = True
            level = 2
            if field.type in products:
                if field.opt:
                    template = "self().visit_%s(*x.m_%s);" % (field.type, field.name)
                else:
                    template = "self().visit_%s(x.m_%s);" % (field.type, field.name)
            else:
                template = "self().visit_%s(*x.m_%s);" % (field.type, field.name)
            if field.seq:
                self.emit('s.append("[");', level)
                self.emit('if (x.n_%s > 0) {' % field.name, level)
                self.emit(    'inc_indent(); s.append("\\n" + indtd);', level+1)
                self.emit(    "for (size_t i=0; i<x.n_%s; i++) {" % field.name, level+1)
                if field.type in sums:
                    self.emit(    "self().visit_%s(*x.m_%s[i]);" % (field.type, field.name), level+2)
                else:
                    self.emit(    "self().visit_%s(x.m_%s[i]);" % (field.type, field.name), level+2)
                self.emit(        'if (i < x.n_%s-1) {' % (field.name), level+2)
                self.emit(            's.append(",\\n" + indtd);', level+3)
                self.emit(        '};', level+2)
                self.emit(    "}", level+1)
                self.emit(    'dec_indent(); s.append("\\n" + indtd);', level+1)
                self.emit('}', level)
                self.emit('s.append("]");', level)
            elif field.opt:
                self.emit("if (x.m_%s) {" % field.name, level)
                self.emit(    template, level+1)
                self.emit("} else {", level)
                self.emit(    's.append("[]");', level+1)
                self.emit("}", 2)
            else:
                self.emit(template, level)
        else:
            if field.type == "identifier":
                if field.seq:
                    assert not field.opt
                    level = 2
                    self.emit('s.append("[");', level)
                    self.emit('if (x.n_%s > 0) {' % field.name, level)
                    self.emit(    'inc_indent(); s.append("\\n" + indtd);', level+1)
                    self.emit(    "for (size_t i=0; i<x.n_%s; i++) {" % field.name, level+1)
                    self.emit(        's.append("\\"" + std::string(x.m_%s[i]) + "\\"");' % (field.name), level+2)
                    self.emit(        'if (i < x.n_%s-1) {' % (field.name), level+2)
                    self.emit(            's.append(",\\n" + indtd);', level+3)
                    self.emit(        '};', level+2)
                    self.emit(    "}", level+1)
                    self.emit(    'dec_indent(); s.append("\\n" + indtd);', level+1)
                    self.emit('}', level)
                    self.emit('s.append("]");', level)
                else:
                    if field.opt:
                        self.emit("if (x.m_%s) {" % field.name, 2)
                        self.emit(    's.append("\\"" + std::string(x.m_%s) + "\\"");' % field.name, 3)
                        self.emit("} else {", 2)
                        self.emit(    's.append("[]");', 3)
                        self.emit("}", 2)
                    else:
                        self.emit('s.append("\\"" + std::string(x.m_%s) + "\\"");' % field.name, 2)
            elif field.type == "node":
                assert not field.opt
                assert field.seq
                level = 2
                mod_name = self.mod.name.lower()
                self.emit('s.append("[");', level)
                self.emit('if (x.n_%s > 0) {' % field.name, level)
                self.emit(    'inc_indent(); s.append("\\n" + indtd);', level+1)
                self.emit(    "for (size_t i=0; i<x.n_%s; i++) {" % field.name, level+1)
                self.emit(        "self().visit_%s(*x.m_%s[i]);" % (mod_name, field.name), level+2)
                self.emit(        'if (i < x.n_%s-1) {' % (field.name), level+2)
                self.emit(            's.append(",\\n" + indtd);', level+3)
                self.emit(        '};', level+2)
                self.emit(    "}", level+1)
                self.emit(    'dec_indent(); s.append("\\n" + indtd);', level+1)
                self.emit('}', level)
                self.emit('s.append("]");', level)
            elif field.type == "symbol_table":
                assert not field.opt
                assert not field.seq
                if field.name == "parent_symtab":
                    level = 2
                    self.emit('s.append(x.m_%s->get_counter());' % field.name, level)
                else:
                    level = 2
                    self.emit('s.append("{");', level)
                    self.emit('inc_indent(); s.append("\\n" + indtd);', level)
                    self.emit('s.append("\\"node\\": \\"SymbolTable" + x.m_%s->get_counter() +"\\"");' % field.name, level)
                    self.emit('s.append(",\\n" + indtd);', level)
                    self.emit('s.append("\\"fields\\": {");', level)
                    self.emit('if (x.m_%s->get_scope().size() > 0) {' % field.name, level)
                    self.emit(    'inc_indent(); s.append("\\n" + indtd);', level+1)
                    self.emit(    'size_t i = 0;', level+1)
                    self.emit(    'for (auto &a : x.m_%s->get_scope()) {' % field.name, level+1)
                    self.emit(        's.append("\\"" + a.first + "\\": ");', level+2)
                    self.emit(        'this->visit_symbol(*a.second);', level+2)
                    self.emit(        'if (i < x.m_%s->get_scope().size()-1) { ' % field.name, level+2)
                    self.emit(        '    s.append(",\\n" + indtd);', level+3)
                    self.emit(        '}', level+2)
                    self.emit(        'i++;', level+2)
                    self.emit(    '}', level+1)
                    self.emit(    'dec_indent(); s.append("\\n" + indtd);', level+1)
                    self.emit('}', level)
                    self.emit('s.append("}");', level)
                    self.emit('dec_indent(); s.append("\\n" + indtd);', level)
                    self.emit('s.append("}");', level)
            elif field.type == "string" and not field.seq:
                if field.opt:
                    self.emit("if (x.m_%s) {" % field.name, 2)
                    self.emit(    's.append("\\"" + str_escape_c(x.m_%s) + "\\"");' % field.name, 3)
                    self.emit("} else {", 2)
                    self.emit(    's.append("[]");', 3)
                    self.emit("}", 2)
                else:
                    self.emit('s.append("\\"" + str_escape_c(x.m_%s) + "\\"");' % field.name, 2)
            elif field.type == "int" and not field.seq:
                if field.opt:
                    self.emit("if (x.m_%s) {" % field.name, 2)
                    self.emit(    's.append(std::to_string(x.m_%s));' % field.name, 3)
                    self.emit("} else {", 2)
                    self.emit(    's.append("[]");', 3)
                    self.emit("}", 2)
                else:
                    self.emit('s.append(std::to_string(x.m_%s));' % field.name, 2)
            elif field.type == "float" and not field.seq and not field.opt:
                self.emit('s.append(std::to_string(x.m_%s));' % field.name, 2)
            elif field.type == "bool" and not field.seq and not field.opt:
                self.emit("if (x.m_%s) {" % field.name, 2)
                self.emit(    's.append("true");', 3)
                self.emit("} else {", 2)
                self.emit(    's.append("false");', 3)
                self.emit("}", 2)
            elif field.type in self.data.simple_types:
                if field.opt:
                    self.emit('s.append("\\"Unimplementedopt\\"");', 2)
                else:
                    self.emit('visit_%sType(x.m_%s);' \
                            % (field.type, field.name), 2)
            else:
                self.emit('s.append("\\"Unimplemented%s\\"");' % field.type, 2)


class ASRTextSymbolTableCollectorVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// ASR text symbol table collector")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class TextSymbolTableCollectorBaseVisitor : public BaseVisitor<StructType>")
        self.emit("{")
        self.emit("private:")
        self.emit(  "StructType& self() { return static_cast<StructType&>(*this); }", 1)
        self.emit("public:")
        super(ASRTextSymbolTableCollectorVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        if tp.name in ["unit", "symbol"]:
            self.visit(tp.value, tp.name)

    def visitSum(self, sum, base):
        if is_simple_sum(sum):
            return
        for tp in sum.types:
            self.visit(tp, base)

    def visitConstructor(self, cons, _):
        self.emit("void visit_%s(const %s_t &x) {" % (cons.name, cons.name), 1)
        owning_symtabs = [
            field for field in cons.fields
            if field.type == "symbol_table" and field.name != "parent_symtab"
        ]
        if owning_symtabs:
            for field in owning_symtabs:
                self.emit("self().register_symbol_table(x.m_%s);" % field.name, 2)
                self.emit("for (auto &item : x.m_%s->get_scope()) {" % field.name, 2)
                self.emit("this->visit_symbol(*item.second);", 3)
                self.emit("}", 2)
        else:
            self.emit("(void)x;", 2)
        self.emit("}", 1)


class ASRTextSerializationVisitorVisitor(ASDLVisitor):

    def visitModule(self, mod):
        ASRTextSymbolTableCollectorVisitor(self.stream, self.data).visit(mod)
        self.emit("")
        self.emit("/" + "*"*78 + "/")
        self.emit("// Lossless ASR text serialization visitor")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class TextSerializationBaseVisitor : public BaseVisitor<StructType>")
        self.emit("{")
        self.emit("private:")
        self.emit(  "StructType& self() { return static_cast<StructType&>(*this); }", 1)
        self.emit("public:")
        self.mod = mod
        super(ASRTextSerializationVisitorVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        super(ASRTextSerializationVisitorVisitor, self).visitType(tp, tp.name)

    def visitSum(self, sum, *args):
        assert isinstance(sum, asdl.Sum)
        if is_simple_sum(sum):
            name = args[0] + "Type"
            self.make_simple_sum_visitor(name, sum.types)
        else:
            for tp in sum.types:
                self.visit(tp, *args)

    def visitProduct(self, prod, name):
        self.make_visitor(name, prod.fields)

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields)

    def make_visitor(self, name, fields):
        serialized_fields = [field for field in fields if field.type != "location"]
        optional = [f for f in serialized_fields if f.opt and f.type in products]
        # An absent optional product field is omitted only when every later
        # one is absent too (written as nil otherwise), so that the reader
        # can match a positional form that omits a trailing run of them.
        written = {}
        for i, field in enumerate(optional):
            written[field.name] = "(%s)" % " || ".join(
                "x.m_%s != nullptr" % f.name for f in optional[i:])
        field_count = str(len(serialized_fields) - len(optional))
        for field in optional:
            field_count += " + %s" % written[field.name]
        self.emit("void visit_%s(const %s_t &x) {" % (name, name), 1)
        self.emit('self().begin_form("%s", %s);' % (name, field_count), 2)
        for field in serialized_fields:
            if field in optional:
                self.emit("if %s {" % written[field.name], 2)
            self.emit('self().begin_field("%s");' % field.name, 2)
            self.visitField(field, name)
            if field in optional:
                self.emit("}", 2)
        self.emit("self().end_form();", 2)
        if len(serialized_fields) == 0:
            self.emit("(void)x;", 2)
        self.emit("}", 1)

    def make_simple_sum_visitor(self, name, types):
        self.emit("void visit_%s(const %s &x) {" % (name, name), 1)
        self.emit("switch (x) {", 2)
        for tp in types:
            self.emit("case (%s::%s):" % (name, tp.name), 3)
            self.emit('self().write_keyword("%s");' % tp.name, 4)
            self.emit("break;", 4)
        self.emit("}", 2)
        self.emit("}", 1)

    def emit_sequence(self, field, element):
        self.emit("self().begin_vector(x.n_%s);" % field.name, 2)
        self.emit("for (size_t i = 0; i < x.n_%s; i++) {" % field.name, 2)
        self.emit("self().begin_element(i);", 3)
        self.emit(element, 3)
        self.emit("}", 2)
        self.emit("self().end_vector();", 2)

    def visitField(self, field, cons_name):
        if (field.type not in asdl.builtin_types and
                field.type not in self.data.simple_types):
            if field.type in products:
                value = "x.m_%s[i]" % field.name if field.seq else "x.m_%s" % field.name
                if field.opt:
                    value = "*" + value
                statement = "self().visit_%s(%s);" % (field.type, value)
            elif field.type == "symbol":
                value = "*x.m_%s[i]" % field.name if field.seq else "*x.m_%s" % field.name
                statement = "self().write_symbol_ref(%s);" % value
            else:
                value = "*x.m_%s[i]" % field.name if field.seq else "*x.m_%s" % field.name
                statement = "self().visit_%s(%s);" % (field.type, value)

            if field.seq:
                self.emit_sequence(field, statement)
            elif field.opt:
                self.emit("if (x.m_%s) {" % field.name, 2)
                self.emit(statement, 3)
                self.emit("} else {", 2)
                self.emit("self().write_nil();", 3)
                self.emit("}", 2)
            else:
                self.emit(statement, 2)
            return

        if field.type == "identifier":
            if field.seq:
                self.emit_sequence(
                    field, "self().write_string(x.m_%s[i]);" % field.name)
            elif field.opt:
                self.emit("if (x.m_%s) {" % field.name, 2)
                self.emit("self().write_string(x.m_%s);" % field.name, 3)
                self.emit("} else {", 2)
                self.emit("self().write_nil();", 3)
                self.emit("}", 2)
            else:
                self.emit("self().write_string(x.m_%s);" % field.name, 2)
        elif field.type == "string":
            assert not field.seq
            if field.opt:
                self.emit("if (x.m_%s) {" % field.name, 2)
                self.emit("self().write_string(x.m_%s);" % field.name, 3)
                self.emit("} else {", 2)
                self.emit("self().write_nil();", 3)
                self.emit("}", 2)
            elif cons_name == "StringConstant" and field.name == "s":
                self.emit("self().write_string_constant(x);", 2)
            else:
                self.emit("self().write_string(x.m_%s);" % field.name, 2)
        elif field.type == "node":
            assert field.seq and not field.opt
            self.emit_sequence(field, "this->visit_asr(*x.m_%s[i]);" % field.name)
        elif field.type == "symbol_table":
            assert not field.seq and not field.opt
            if field.name == "parent_symtab":
                self.emit("self().write_symbol_table_ref(*x.m_%s);" % field.name, 2)
            else:
                self.emit('self().begin_form("SymbolTable", 2);', 2)
                self.emit('self().begin_field("id");', 2)
                self.emit("self().write_symbol_table_ref(*x.m_%s);" % field.name, 2)
                self.emit('self().begin_field("symbols");', 2)
                self.emit("self().begin_map(x.m_%s->get_scope().size());" % field.name, 2)
                self.emit("size_t item_index = 0;", 2)
                self.emit("for (auto &item : x.m_%s->get_scope()) {" % field.name, 2)
                self.emit("self().begin_map_entry(item.first, item_index++);", 3)
                self.emit("this->visit_symbol(*item.second);", 3)
                self.emit("}", 2)
                self.emit("self().end_map();", 2)
                self.emit("self().end_form();", 2)
        elif field.type == "int":
            assert not field.seq
            if field.opt:
                self.emit("if (x.m_%s) {" % field.name, 2)
                self.emit("self().write_int(x.m_%s);" % field.name, 3)
                self.emit("} else {", 2)
                self.emit("self().write_nil();", 3)
                self.emit("}", 2)
            elif cons_name == "IntegerConstant" and field.name == "n":
                self.emit("self().write_integer_constant(x);", 2)
            else:
                self.emit("self().write_int(x.m_%s);" % field.name, 2)
        elif field.type == "float":
            assert not field.seq and not field.opt
            if cons_name == "RealConstant" and field.name == "r":
                self.emit("self().write_real_constant(x);", 2)
            elif cons_name == "ComplexConstant":
                self.emit("self().write_complex_constant_part(x, x.m_%s);"
                    % field.name, 2)
            else:
                self.emit("self().write_float(x.m_%s);" % field.name, 2)
        elif field.type == "bool":
            assert not field.seq and not field.opt
            self.emit("self().write_bool(x.m_%s);" % field.name, 2)
        elif field.type == "void":
            assert not field.seq and not field.opt
            self.emit("self().write_bytes(x.m_%s, x.m_n_data);" % field.name, 2)
        elif field.type in self.data.simple_types:
            assert not field.seq and not field.opt
            self.emit("self().visit_%sType(x.m_%s);" % (field.type, field.name), 2)
        else:
            raise Exception("Unimplemented ASR text field type: " + field.type)


class ASRTextDeserializationVisitorVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.sum_constructors = {}
        for definition in mod.dfns:
            if isinstance(definition.value, asdl.Sum) and \
                    not is_simple_sum(definition.value):
                self.sum_constructors[definition.name] = [
                    constructor.name for constructor in definition.value.types
                ]

        self.emit("/" + "*"*78 + "/")
        self.emit("// Lossless ASR text deserialization visitor")
        self.emit("")
        self.emit("template <class StructType, class ValueType>")
        self.emit("class TextDeserializationBaseVisitor")
        self.emit("{")
        self.emit("private:")
        self.emit("StructType& self() {", 1)
        self.emit("return static_cast<StructType&>(*this);", 2)
        self.emit("}", 1)
        self.emit("public:")
        self.emit("using TextValue = ValueType;", 1)
        self.emit("bool deserialize_node(const TextValue &value,", 1)
        self.emit("        asr_t *&result) {", 2)
        self.emit("std::string name;", 2)
        self.emit("if (!self().decode_form_name(value, name)) return false;", 2)
        for sum_name, constructors in self.sum_constructors.items():
            for constructor in constructors:
                self.emit('if (name == "%s") {' % constructor, 2)
                self.emit("%s_t *node;" % constructor, 3)
                self.emit("if (!deserialize_%s(value, node)) return false;"
                    % constructor, 3)
                self.emit("result = (asr_t *)node;", 3)
                self.emit("return true;", 3)
                self.emit("}", 2)
        self.emit('self().schema_error(value, "unknown ASR constructor \'" +')
        self.emit("    name + \"'\");", 3)
        self.emit("return false;", 2)
        self.emit("}", 1)
        self.mod = mod
        super(ASRTextDeserializationVisitorVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        self.visit(tp.value, tp.name)

    def visitSum(self, sum, base):
        if is_simple_sum(sum):
            self.make_simple_sum_deserializer(base, sum.types)
            return
        self.emit("bool deserialize_%s(const TextValue &value," % base, 1)
        self.emit("        %s_t *&result) {" % base, 2)
        self.emit("std::string name;", 2)
        self.emit("if (!self().decode_form_name(value, name)) return false;", 2)
        for constructor in sum.types:
            self.emit('if (name == "%s") {' % constructor.name, 2)
            self.emit("%s_t *node;" % constructor.name, 3)
            self.emit("if (!deserialize_%s(value, node)) return false;"
                % constructor.name, 3)
            self.emit("result = (%s_t *)node;" % base, 3)
            self.emit("return true;", 3)
            self.emit("}", 2)
        self.emit('self().schema_error(value, "expected %s constructor, found \'" +'
            % base, 2)
        self.emit("    name + \"'\");", 3)
        self.emit("return false;", 2)
        self.emit("}", 1)
        for constructor in sum.types:
            self.visit(constructor, base)

    def visitProduct(self, product, name):
        self.make_product_deserializer(name, product.fields)

    def visitConstructor(self, constructor, _):
        self.make_constructor_deserializer(
            constructor.name, constructor.fields)

    def make_simple_sum_deserializer(self, name, constructors):
        self.emit("bool deserialize_%s(const TextValue &value," % name, 1)
        self.emit("        %sType &result) {" % name, 2)
        self.emit("std::string keyword;", 2)
        self.emit("if (!self().decode_keyword(value, keyword)) return false;", 2)
        for constructor in constructors:
            self.emit('if (keyword == "%s") {' % constructor.name, 2)
            self.emit("result = %sType::%s;" % (name, constructor.name), 3)
            self.emit("return true;", 3)
            self.emit("}", 2)
        self.emit('self().schema_error(value, "unknown %s value \'" +' % name, 2)
        self.emit("    keyword + \"'\");", 3)
        self.emit("return false;", 2)
        self.emit("}", 1)

    def field_names(self, fields):
        return [field.name for field in fields if field.type != "location"]

    def emit_form_decode(self, name, fields):
        names = self.field_names(fields)
        quoted = ", ".join(['"%s"' % field_name for field_name in names])
        self.emit("std::vector<const TextValue *> fields;", 2)
        optional = [f.name for f in fields if f.opt and f.type in products]
        defaults = ', {%s}' % ', '.join('"%s"' % f for f in optional) if optional else ''
        self.emit('if (!self().decode_form(value, "%s", {%s}, fields%s)) {'
            % (name, quoted, defaults), 2)
        self.emit("return false;", 3)
        self.emit("}", 2)
        return {field_name: index for index, field_name in enumerate(names)}

    def emit_sequence_decode(self, field, value, local):
        self.emit("std::vector<const TextValue *> values_%s;" % local, 2)
        self.emit("if (!self().decode_vector(%s, values_%s)) return false;"
            % (value, local), 2)
        if field.type in products:
            cpp_type = "%s_t" % field.type
        else:
            if field.type == "identifier":
                cpp_type = "char *"
            elif field.type == "node":
                cpp_type = "asr_t *"
            else:
                cpp_type = "%s_t *" % field.type
        self.emit("Vec<%s> v_%s;" % (cpp_type, local), 2)
        self.emit("v_%s.reserve(self().allocator(), values_%s.size());"
            % (local, local), 2)
        self.emit("for (const TextValue *item : values_%s) {" % local, 2)
        if field.type in products:
            self.emit("%s_t decoded{};" % field.type, 3)
            self.emit("if (!deserialize_%s(*item, decoded)) return false;"
                % field.type, 3)
        elif field.type == "identifier":
            self.emit("char *decoded;", 3)
            self.emit("if (!self().decode_string(*item, decoded)) return false;", 3)
        elif field.type == "node":
            self.emit("asr_t *decoded;", 3)
            self.emit("if (!deserialize_node(*item, decoded)) return false;", 3)
        elif field.type == "symbol":
            self.emit("symbol_t *decoded;", 3)
            self.emit("if (!self().decode_symbol_ref(*item, decoded)) return false;", 3)
        else:
            self.emit("%s_t *decoded;" % field.type, 3)
            self.emit("if (!deserialize_%s(*item, decoded)) return false;"
                % field.type, 3)
        self.emit("v_%s.push_back(self().allocator(), decoded);" % local, 3)
        self.emit("}", 2)

    def emit_scalar_decode(self, field, value, local, form_value):
        if field.type == "location":
            self.emit("Location *m_%s = self().make_location(" % local, 2)
            self.emit("    self().node_location(%s));" % form_value, 3)
            return

        if field.opt:
            if field.type in products:
                cpp_type = "%s_t *" % field.type
            elif field.type in ["identifier", "string"]:
                cpp_type = "char *"
            else:
                cpp_type = "%s_t *" % field.type
            self.emit("%s m_%s = nullptr;" % (cpp_type, local), 2)
            self.emit("if (!self().is_nil(%s)) {" % value, 2)
            indent = 3
        else:
            indent = 2

        target = "m_%s" % local
        if not field.opt:
            if field.type in products:
                self.emit("%s_t %s{};" % (field.type, target), indent)
            elif field.type in ["identifier", "string"]:
                self.emit("char *%s;" % target, indent)
            elif field.type == "int":
                self.emit("int64_t %s;" % target, indent)
            elif field.type == "float":
                self.emit("double %s;" % target, indent)
            elif field.type == "bool":
                self.emit("bool %s;" % target, indent)
            elif field.type == "symbol_table":
                self.emit("SymbolTable *%s;" % target, indent)
            elif field.type == "void":
                self.emit("void *%s;" % target, indent)
            elif field.type in self.data.simple_types:
                self.emit("%sType %s;" % (field.type, target), indent)
            else:
                self.emit("%s_t *%s;" % (field.type, target), indent)

        if field.opt and field.type in products:
            self.emit("%s = self().allocator().template make_new<%s_t>();"
                % (target, field.type), indent)

        if field.type in products:
            expression = "*%s" % target if field.opt else target
            self.emit("if (!deserialize_%s(%s, %s)) return false;"
                % (field.type, value, expression), indent)
        elif field.type in ["identifier", "string"]:
            self.emit("if (!self().decode_string(%s, %s)) return false;"
                % (value, target), indent)
        elif field.type == "int":
            self.emit("if (!self().decode_int(%s, %s)) return false;"
                % (value, target), indent)
        elif field.type == "float":
            self.emit("if (!self().decode_float(%s, %s)) return false;"
                % (value, target), indent)
        elif field.type == "bool":
            self.emit("if (!self().decode_bool(%s, %s)) return false;"
                % (value, target), indent)
        elif field.type == "symbol_table":
            helper = "decode_symbol_table_ref" \
                if field.name == "parent_symtab" else "decode_symbol_table"
            self.emit("if (!self().%s(%s, %s)) return false;"
                % (helper, value, target), indent)
        elif field.type == "symbol":
            self.emit("if (!self().decode_symbol_ref(%s, %s)) return false;"
                % (value, target), indent)
        elif field.type == "void":
            self.emit("if (!self().decode_bytes(%s, %s, m_n_data)) return false;"
                % (value, target), indent)
        elif field.type in self.data.simple_types:
            self.emit("if (!deserialize_%s(%s, %s)) return false;"
                % (field.type, value, target), indent)
        else:
            self.emit("if (!deserialize_%s(%s, %s)) return false;"
                % (field.type, value, target), indent)

        if field.opt:
            self.emit("}", 2)

    def emit_fields(self, name, fields, field_indexes):
        args = []
        for field in fields:
            local = field.name
            if field.type == "location":
                value = "value"
                self.emit_scalar_decode(field, value, local, "value")
                args.append("m_%s" % local)
                continue
            value = "*fields[%d]" % field_indexes[field.name]
            if field.seq:
                self.emit_sequence_decode(field, value, local)
                args.extend(["v_%s.p" % local, "v_%s.n" % local])
            else:
                self.emit_scalar_decode(field, value, local, "value")
                args.append("m_%s" % local)
        return args

    def make_constructor_deserializer(self, name, fields):
        self.emit("bool deserialize_%s(const TextValue &value," % name, 1)
        self.emit("        %s_t *&result) {" % name, 2)
        indexes = self.emit_form_decode(name, fields)
        self.emit("Location loc = self().node_location(value);", 2)
        args = self.emit_fields(name, fields, indexes)
        make_args = ["self().allocator()", "loc"] + args
        self.emit("result = down_cast2<%s_t>(make_%s_t(%s));"
            % (name, name, ", ".join(make_args)), 2)
        self.emit("return true;", 2)
        self.emit("}", 1)

    def make_product_deserializer(self, name, fields):
        self.emit("bool deserialize_%s(const TextValue &value," % name, 1)
        self.emit("        %s_t &result) {" % name, 2)
        indexes = self.emit_form_decode(name, fields)
        args = self.emit_fields(name, fields, indexes)
        arg_index = 0
        for field in fields:
            if field.seq:
                self.emit("result.m_%s = %s;" % (field.name, args[arg_index]), 2)
                self.emit("result.n_%s = %s;" % (
                    field.name, args[arg_index + 1]), 2)
                arg_index += 2
            else:
                self.emit("result.m_%s = %s;" % (field.name, args[arg_index]), 2)
                arg_index += 1
        self.emit("return true;", 2)
        self.emit("}", 1)


class ASRSymbolHelperVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.symbol_constructors = []
        self.ownership_constructors = {}
        self.parent_symtab_constructors = set()
        super(ASRSymbolHelperVisitor, self).visitModule(mod)
        self.emit("/" + "*"*78 + "/")
        self.emit("// Exhaustive symbol allocation and fill helpers")
        self.emit("")
        self.emit("static inline symbol_t *make_symbol_stub(Allocator &al,")
        self.emit("        symbolType type, const Location &loc) {")
        self.emit("switch (type) {", 1)
        for name in self.symbol_constructors:
            self.emit("case symbolType::%s: {" % name, 2)
            self.emit("symbol_t *symbol = "
                "(symbol_t *)al.make_new<%s_t>();" % name, 3)
            self.emit("symbol->type = symbolType::%s;" % name, 3)
            self.emit("symbol->base.type = asrType::symbol;", 3)
            self.emit("symbol->base.loc = loc;", 3)
            self.emit("return symbol;", 3)
            self.emit("}", 2)
        self.emit("}", 1)
        self.emit('throw LCompilersException("Unknown ASR symbol type");', 1)
        self.emit("}")
        self.emit("")
        self.emit("static inline void fill_symbol_stub(symbol_t *destination,")
        self.emit("        const symbol_t *source) {")
        self.emit("LCOMPILERS_ASSERT(destination != nullptr);", 1)
        self.emit("LCOMPILERS_ASSERT(source != nullptr);", 1)
        self.emit("LCOMPILERS_ASSERT(destination->type == source->type);", 1)
        self.emit("switch (source->type) {", 1)
        for name in self.symbol_constructors:
            self.emit("case symbolType::%s:" % name, 2)
            self.emit("std::memcpy(destination, source, sizeof(%s_t));" % name, 3)
            self.emit("return;", 3)
        self.emit("}", 1)
        self.emit('throw LCompilersException("Unknown ASR symbol type");', 1)
        self.emit("}")
        self.emit("")
        self.emit("static inline bool symbol_type_from_name(")
        self.emit("        const std::string &name, symbolType &type) {")
        for name in self.symbol_constructors:
            self.emit('if (name == "%s") {' % name, 1)
            self.emit("type = symbolType::%s;" % name, 2)
            self.emit("return true;", 2)
            self.emit("}", 1)
        self.emit("return false;", 1)
        self.emit("}")
        self.emit("")
        self.emit("class SymbolTableParentFixer")
        self.emit("    : public BaseVisitor<SymbolTableParentFixer> {")
        self.emit("SymbolTable *current_symtab = nullptr;", 1)
        self.emit("public:")
        unit_field = self.ownership_constructors["TranslationUnit"]
        self.emit("void visit_TranslationUnit(const TranslationUnit_t &x) {", 1)
        self.emit("current_symtab = x.m_%s;" % unit_field, 2)
        self.emit("current_symtab->parent = nullptr;", 2)
        self.emit("current_symtab->asr_owner = (asr_t *)&x;", 2)
        self.emit("for (auto &item : current_symtab->get_scope()) {", 2)
        self.emit("this->visit_symbol(*item.second);", 3)
        self.emit("}", 2)
        self.emit("}", 1)
        for name in self.symbol_constructors:
            self.emit("void visit_%s(const %s_t &x) {" % (name, name), 1)
            if name in self.ownership_constructors:
                field = self.ownership_constructors[name]
                self.emit("SymbolTable *parent = current_symtab;", 2)
                self.emit("current_symtab = x.m_%s;" % field, 2)
                self.emit("current_symtab->parent = parent;", 2)
                self.emit("current_symtab->asr_owner = (asr_t *)&x;", 2)
                self.emit("for (auto &item : current_symtab->get_scope()) {", 2)
                self.emit("this->visit_symbol(*item.second);", 3)
                self.emit("}", 2)
                self.emit("current_symtab = parent;", 2)
            else:
                self.emit("(void)x;", 2)
            self.emit("}", 1)
        self.emit("};")
        self.emit("")
        self.emit("static inline void fix_symbol_table_parents(")
        self.emit("        TranslationUnit_t &unit) {")
        self.emit("SymbolTableParentFixer fixer;", 1)
        self.emit("fixer.visit_TranslationUnit(unit);", 1)
        self.emit("}")
        self.emit("")
        self.emit("static inline void set_symbol_parent_symtab(symbol_t *sym,")
        self.emit("        SymbolTable *parent) {")
        self.emit("if (!sym) return;", 1)
        self.emit("switch (sym->type) {", 1)
        for name in self.symbol_constructors:
            self.emit("case symbolType::%s:" % name, 2)
            if name in self.parent_symtab_constructors:
                self.emit("down_cast<%s_t>(sym)->m_parent_symtab = parent;" % name, 3)
            elif name in self.ownership_constructors:
                field = self.ownership_constructors[name]
                self.emit("down_cast<%s_t>(sym)->m_%s->parent = parent;" % (name, field), 3)
            else:
                raise AssertionError(
                    "Symbol constructor '%s' has neither parent_symtab nor an owned symbol_table"
                    % name)
            self.emit("return;", 3)
        self.emit("}", 1)
        self.emit('throw LCompilersException("Unknown ASR symbol type");', 1)
        self.emit("}")
        SymbolRefWalkVisitorVisitor(self.stream, self.data).visit(mod)

    def visitType(self, tp):
        if tp.name in ["unit", "symbol"]:
            self.visit(tp.value, tp.name)

    def visitSum(self, sum, base):
        assert not is_simple_sum(sum)
        for constructor in sum.types:
            if base == "symbol":
                self.symbol_constructors.append(constructor.name)
            owning = [
                field.name for field in constructor.fields
                if field.type == "symbol_table"
                and field.name != "parent_symtab"
            ]
            has_parent = any(
                field.type == "symbol_table" and field.name == "parent_symtab"
                for field in constructor.fields
            )
            if owning:
                assert len(owning) == 1
                self.ownership_constructors[constructor.name] = owning[0]
            if has_parent and base == "symbol":
                assert constructor.name not in self.ownership_constructors
                self.parent_symtab_constructors.add(constructor.name)


class SymbolRefWalkVisitorVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("")
        self.emit("/" + "*"*78 + "/")
        self.emit("// Exhaustive Symbol Reference Walk Visitor base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class BaseSymbolRefWalkVisitor : public BaseVisitor<StructType>")
        self.emit("{")
        self.emit("private:")
        self.emit("    StructType& self() { return static_cast<StructType&>(*this); }")
        self.emit("public:")
        self.emit("    void visit_symbol_ref(symbol_t *&s) { (void)s; }")
        super(SymbolRefWalkVisitorVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        if not (isinstance(tp.value, asdl.Sum) and is_simple_sum(tp.value)):
            super(SymbolRefWalkVisitorVisitor, self).visitType(tp, tp.name)

    def visitProduct(self, prod, name):
        self.make_visitor(name, prod.fields)

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields)

    def make_visitor(self, name, fields):
        self.emit("void visit_%s(const %s_t &x) {" % (name, name), 1)
        self.used = False
        for field in fields:
            self.visitField(field)
        if not self.used:
            self.emit("(void)x; // Suppress unused warning", 2)
        self.emit("}", 1)

    def visitField(self, field):
        if (field.type not in asdl.builtin_types and
                field.type not in self.data.simple_types):
            self.used = True
            if field.seq:
                self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, 2)
                if field.type in products:
                    self.emit("self().visit_%s(x.m_%s[i]);" % (field.type, field.name), 3)
                elif field.type == "symbol":
                    self.emit("if (x.m_%s[i]) self().visit_symbol_ref(x.m_%s[i]);" % (field.name, field.name), 3)
                else:
                    self.emit("if (x.m_%s[i]) self().visit_%s(*x.m_%s[i]);" % (field.name, field.type, field.name), 3)
                self.emit("}", 2)
            else:
                if field.type in products:
                    if field.opt:
                        self.emit("if (x.m_%s) {" % field.name, 2)
                        self.emit("self().visit_%s(*x.m_%s);" % (field.type, field.name), 3)
                        self.emit("}", 2)
                    else:
                        self.emit("self().visit_%s(x.m_%s);" % (field.type, field.name), 2)
                elif field.type == "symbol":
                    self.emit("if (x.m_%s) {" % field.name, 2)
                    self.emit("self().visit_symbol_ref(const_cast<symbol_t *&>(x.m_%s));" % field.name, 3)
                    self.emit("}", 2)
                else:
                    self.emit("if (x.m_%s) {" % field.name, 2)
                    self.emit("self().visit_%s(*x.m_%s);" % (field.type, field.name), 3)
                    self.emit("}", 2)
        elif field.type == "node" and field.seq:
            self.used = True
            self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, 2)
            self.emit("if (x.m_%s[i]) self().visit_asr(*x.m_%s[i]);" % (field.name, field.name), 3)
            self.emit("}", 2)
        elif field.type == "symbol_table" and field.name != "parent_symtab":
            self.used = True
            self.emit("for (auto &a : x.m_%s->get_scope()) {" % field.name, 2)
            self.emit("self().visit_symbol(*a.second);", 3)
            self.emit("}", 2)


# Constructors whose serialized (wire) format cannot be derived from their ASDL
# declaration alone. Every deviation from the generic scheme belongs here, so
# that SerializationVisitorVisitor and DeserializationVisitorVisitor stay free
# of node specific knowledge. Recognized keys:
#
#   "order":  field order on the wire. It defaults to the ASDL declaration
#             order, which is also the argument order of `make_<Node>_t()`;
#             list a constructor here only when the two have to differ.
#   "fields": maps a field name to the C++ statement emitted for it instead of
#             the generic one, under the keys "write" and "read".
#
# RealConstant: a `real(16)` value does not fit into `double m_r`; m_r instead
# packs a pointer to 16 separately allocated bytes holding the binary128
# payload (see real_constant_pack_r16() in asr_utils.h). Writing that pointer
# into a module file would leave a dangling pointer once the file is read back,
# so the payload itself is serialized, and how wide it is depends on the kind
# stored in `type`. `type` therefore has to precede `r` on the wire. The kind
# dependent transfer itself lives in write_real()/read_real() in
# serialization.cpp.
#
# ComplexConstant: the same holds for the `re` and `im` parts of a `complex(16)`
# value, which are written and read by write_complex_part()/read_complex_part().
#
# ArrayConstant: `type` precedes `n_data` and `data` on the wire so that
# write_array_constant_data()/read_array_constant_data() in serialization.cpp
# can dispatch on the element type (StructType/CPtr pointer arrays, Real(10)
# canonical binary128 payloads, or raw byte buffers) without leaking host
# sizeof(void*) or sizeof(long double) into the wire format.
serialization_overrides = {
    "IntegerConstant": {
        "order": ["type", "n", "intboz_type"],
        "fields": {
            "n": {
                "write": "self().write_integer_constant(x.m_n, x.m_type);",
                "read": "int64_t m_n = self().read_integer_constant(m_type);",
            },
        },
    },
    "RealConstant": {
        "order": ["type", "r"],
        "fields": {
            "r": {
                "write": "self().write_real(x.m_r, x.m_type);",
                "read": "double m_r = self().read_real(m_type);",
            },
        },
    },
    "ComplexConstant": {
        "order": ["type", "re", "im"],
        "fields": {
            "re": {
                "write": "self().write_complex_part(x.m_re, x.m_type);",
                "read": "double m_re = self().read_complex_part(m_type);",
            },
            "im": {
                "write": "self().write_complex_part(x.m_im, x.m_type);",
                "read": "double m_im = self().read_complex_part(m_type);",
            },
        },
    },
    "ArrayConstant": {
        "order": ["type", "n_data", "data", "storage_format"],
        "fields": {
            "n_data": {
                "write": "// Written as part of data by write_array_constant_data().",
                "read": "int64_t m_n_data = 0;",
            },
            "data": {
                "write": "self().write_array_constant_data(x.m_data, x.m_n_data, x.m_type);",
                "read": "void *m_data = self().read_array_constant_data(m_type, m_n_data);",
            },
        },
    },
}


def serialization_fields(name, fields):
    """Return `fields` in the order they appear on the wire."""
    order = serialization_overrides.get(name, {}).get("order")
    if order is None:
        return fields
    by_name = {f.name: f for f in fields}
    assert sorted(order) == sorted(by_name), \
        "serialization_overrides['%s']['order'] must list every field" % name
    return [by_name[field_name] for field_name in order]


def serialization_override(name, field_name, direction):
    """C++ statement for a field, or None to emit the generic one.

    `direction` is "write" for serialization and "read" for deserialization.
    """
    return serialization_overrides.get(name, {}) \
        .get("fields", {}).get(field_name, {}).get(direction)


class SerializationVisitorVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Serialization Visitor base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class SerializationBaseVisitor : public BaseVisitor<StructType>")
        self.emit("{")
        self.emit("private:")
        self.emit(  "StructType& self() { return static_cast<StructType&>(*this); }", 1)
        self.emit(  "uint32_t previous_loc_first = 0;", 1)
        self.emit("public:")
        # Nodes are written in source order, mostly, so the start of a
        # location is written relative to the previous one and its end
        # relative to its start: small numbers that take one or two bytes.
        self.emit(  "void write_location(const Location &loc) {", 1)
        self.emit(    "self().write_int64(zigzag_encode((int64_t)loc.first - (int64_t)previous_loc_first));", 2)
        self.emit(    "self().write_int64(zigzag_encode((int64_t)loc.last - (int64_t)loc.first));", 2)
        self.emit(    "previous_loc_first = loc.first;", 2)
        self.emit(  "}", 1)
        if mod.name.upper() == "ASR":
            self.emit(  "void write_scope(const SymbolTable &symtab, bool is_tu) {", 1)
            self.emit(    "(void)is_tu;", 2)
            self.emit(    "self().write_int64(symtab.get_scope().size());", 2)
            self.emit(    "for (auto &a : symtab.get_scope()) {", 2)
            self.emit(      "if (ASR::is_a<ASR::Function_t>(*a.second)) {", 3)
            self.emit(        "continue;", 4)
            self.emit(      "}", 3)
            self.emit(      "self().write_string(a.first);", 3)
            self.emit(      "this->visit_symbol(*a.second);", 3)
            self.emit(    "}", 2)
            self.emit(    "for (auto &a : symtab.get_scope()) {", 2)
            self.emit(      "if (ASR::is_a<ASR::Function_t>(*a.second)) {", 3)
            self.emit(        "self().write_string(a.first);", 3)
            self.emit(        "this->visit_symbol(*a.second);", 3)
            self.emit(      "}", 3)
            self.emit(    "}", 2)
            self.emit(  "}", 1)
        self.mod = mod
        super(SerializationVisitorVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        super(SerializationVisitorVisitor, self).visitType(tp, tp.name)

    def visitSum(self, sum, *args):
        assert isinstance(sum, asdl.Sum)
        if is_simple_sum(sum):
            name = args[0] + "Type"
            self.make_simple_sum_visitor(name, sum.types)
        else:
            for tp in sum.types:
                self.visit(tp, *args)

    def visitProduct(self, prod, name):
        self.make_visitor(name, prod.fields, False)

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields, True)

    def make_visitor(self, name, fields, cons):
        self.emit("void visit_%s(const %s_t &x) {" % (name, name), 1)
        if cons:
            self.emit(    'self().write_int8(x.base.type);', 2)
            self.emit(    'self().write_location(x.base.base.loc);', 2)
        else:
            self.emit(    'self().write_location(x.loc);', 2)
        self.used = False
        for n, field in enumerate(serialization_fields(name, fields)):
            self.visitField(field, cons, name)
        if not self.used:
            # Note: a better solution would be to change `&x` to `& /* x */`
            # above, but we would need to change emit to return a string.
            self.emit("(void)x; // Suppress unused warning", 2)
        self.emit("}", 1)

    def make_simple_sum_visitor(self, name, types):
        self.emit("void visit_%s(const %s &x) {" % (name, name), 1)
        self.emit(    'self().write_int8(x);', 2)
        self.emit("}", 1)

    def visitField(self, field, cons, cons_name):
        custom = serialization_override(cons_name, field.name, "write")
        if custom is not None:
            self.used = True
            self.emit(custom, 2)
            return
        if (field.type not in asdl.builtin_types and
            field.type not in self.data.simple_types):
            self.used = True
            level = 2
            if field.type in products:
                if field.opt:
                    template = "self().visit_%s(*x.m_%s);" % (field.type, field.name)
                else:
                    template = "self().visit_%s(x.m_%s);" % (field.type, field.name)
            else:
                if field.type == "symbol":
                    if cons_name == "ExternalSymbol":
                        template = "// We skip the symbol for ExternalSymbol"
                    else:
                        template = "self().write_symbol(*x.m_%s);" \
                            % field.name
                else:
                    template = "self().visit_%s(*x.m_%s);" % (field.type, field.name)
            if field.seq:
                self.emit('self().write_int64(x.n_%s);' % field.name, level)
                self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                if field.type == "symbol":
                    self.emit("self().write_symbol(*x.m_%s[i]);" % (field.name), level+1)
                elif field.type in sums:
                    self.emit("self().visit_%s(*x.m_%s[i]);" % (field.type, field.name), level+1)
                else:
                    self.emit("self().visit_%s(x.m_%s[i]);" % (field.type, field.name), level+1)
                self.emit("}", level)
            elif field.opt:
                self.emit("if (x.m_%s) {" % field.name, 2)
                self.emit(    'self().write_bool(true);', 3)
                self.emit(template, 3)
                self.emit("} else {", 2)
                self.emit(    'self().write_bool(false);', 3)
                self.emit("}", 2)
            else:
                self.emit(template, level)
        else:
            if field.type == "identifier":
                if field.seq:
                    assert not field.opt
                    level = 2
                    self.emit('self().write_int64(x.n_%s);' % field.name, level)
                    self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                    self.emit("self().write_string(x.m_%s[i]);" % (field.name), level+1)
                    self.emit("}", level)
                else:
                    if field.opt:
                        self.emit("if (x.m_%s) {" % field.name, 2)
                        self.emit(    'self().write_bool(true);', 3)
                        self.emit(    'self().write_string(x.m_%s);' % field.name, 3)
                        self.emit("} else {", 2)
                        self.emit(    'self().write_bool(false);', 3)
                        self.emit("}", 2)
                    else:
                        self.emit('self().write_string(x.m_%s);' % field.name, 2)
            elif field.type == "node":
                assert not field.opt
                assert field.seq
                level = 2
                self.emit('self().write_int64(x.n_%s);' % field.name, level)
                self.emit("for (size_t i=0; i<x.n_%s; i++) {" % field.name, level)
                mod_name = self.mod.name.lower()
                self.emit("self().write_int8(x.m_%s[i]->type);" % \
                        field.name, level+1)
                self.emit("self().visit_%s(*x.m_%s[i]);" % (mod_name, field.name), level+1)
                self.emit("}", level)
            elif field.type == "void":
                self.emit('self().write_void(x.m_data, x.m_n_data);', 2)
            elif field.type == "symbol_table":
                assert not field.opt
                assert not field.seq
                # TODO: write the symbol table consistent with the reader:
                if field.name == "parent_symtab":
                    level = 2
                    self.emit('self().write_int64(x.m_%s->counter);' % field.name, level)
                else:
                    level = 2
                    is_tu = "true" if cons_name == "TranslationUnit" else "false"
                    self.emit('self().write_int64(x.m_%s->counter);' % field.name, level)
                    self.emit('self().write_scope(*x.m_%s, %s);' % (field.name, is_tu), level)
            elif field.type == "string" and not field.seq:
                if field.opt:
                    self.emit("if (x.m_%s) {" % field.name, 2)
                    self.emit(    'self().write_bool(true);', 3)
                    self.emit(    'self().write_string(x.m_%s);' % field.name, 3)
                    self.emit("} else {", 2)
                    self.emit(    'self().write_bool(false);', 3)
                    self.emit("}", 2)
                else:
                    self.emit('self().write_string(x.m_%s);' % field.name, 2)
            elif field.type == "int" and not field.seq:
                if field.opt:
                    self.emit("if (x.m_%s) {" % field.name, 2)
                    self.emit(    'self().write_bool(true);', 3)
                    self.emit(    'self().write_int64(x.m_%s);' % field.name, 3)
                    self.emit("} else {", 2)
                    self.emit(    'self().write_bool(false);', 3)
                    self.emit("}", 2)
                else:
                    self.emit('self().write_int64(x.m_%s);' % field.name, 2)
            elif field.type == "bool" and not field.seq and not field.opt:
                self.emit("if (x.m_%s) {" % field.name, 2)
                self.emit(    'self().write_bool(true);', 3)
                self.emit("} else {", 2)
                self.emit(    'self().write_bool(false);', 3)
                self.emit("}", 2)
            elif field.type == "float" and not field.seq and not field.opt:
                self.emit('self().write_float64(x.m_%s);' % field.name, 2)
            elif field.type == "void":
                assert True
            elif field.type == "location":
                # self.emit("if (x.m_%s != nullptr) {" % field.name, 2)
                # self.emit('self().write_int64(x.m_%s->first);' % field.name, 3)
                # self.emit('self().write_int64(x.m_%s->last);' % field.name, 3)
                # self.emit("} else {", 2)
                self.emit('self().write_int64(0);', 2)
                self.emit('self().write_int64(0);', 2)
                # self.emit("}", 2)
            elif field.type in self.data.simple_types:
                if field.opt:
                    raise Exception("Unimplemented opt for field type: " + field.type);
                else:
                    self.emit('visit_%sType(x.m_%s);' \
                            % (field.type, field.name), 2)
            else:
                raise Exception("Unimplemented field type: " + field.type);

class DeserializationVisitorVisitor(ASDLVisitor):

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Deserialization Visitor base class")
        self.emit("")
        self.emit("template <class StructType>")
        self.emit("class DeserializationBaseVisitor : public BaseVisitor<StructType>")
        self.emit("{")
        self.emit("private:")
        self.emit(  "StructType& self() { return static_cast<StructType&>(*this); }", 1)
        self.emit("public:")
        self.emit(  "Allocator &al;", 1)
        self.emit(  "bool load_symtab_id;", 1)
        self.emit(  "uint32_t offset = 0;", 1)
        self.emit(  "uint32_t previous_loc_first = 0;", 1)
        self.emit(  "std::map<uint64_t,SymbolTable*> id_symtab_map;", 1)
        self.emit(  r"DeserializationBaseVisitor(Allocator &al, bool load_symtab_id, uint32_t offset) : al{al}, load_symtab_id{load_symtab_id}, offset{offset} {}", 1)
        # Location positions are uint32_t but serialized as 64-bit integers.
        # Reject values that cannot have come from a Location; adding the
        # position offset keeps the existing uint32_t (modular) arithmetic.
        self.emit(  "uint32_t read_location_position(uint32_t position_offset) {", 1)
        self.emit(    "uint64_t position = self().read_int64();", 2)
        self.emit(    "if (position > std::numeric_limits<uint32_t>::max()) {", 2)
        self.emit(      'throw LCompilersException("Location position out of range in deserialization");', 3)
        self.emit(    "}", 2)
        self.emit(    "return static_cast<uint32_t>(position) + position_offset;", 2)
        self.emit(  "}", 1)
        # Counterpart of SerializationBaseVisitor::write_location().
        self.emit(  "Location read_location() {", 1)
        # A difference of two positions fits in 33 bits; checking that first
        # keeps the sums below from overflowing on a corrupt file.
        self.emit(    "int64_t d_first = zigzag_decode(self().read_int64());", 2)
        self.emit(    "int64_t d_last = zigzag_decode(self().read_int64());", 2)
        self.emit(    "const int64_t max_d = std::numeric_limits<uint32_t>::max();", 2)
        self.emit(    "if (d_first < -max_d || d_first > max_d || d_last < -max_d || d_last > max_d) {", 2)
        self.emit(      'throw LCompilersException("Location position out of range in deserialization");', 3)
        self.emit(    "}", 2)
        self.emit(    "int64_t first = (int64_t)previous_loc_first + d_first;", 2)
        self.emit(    "int64_t last = first + d_last;", 2)
        self.emit(    "if (first < 0 || first > max_d || last < 0 || last > max_d) {", 2)
        self.emit(      'throw LCompilersException("Location position out of range in deserialization");', 3)
        self.emit(    "}", 2)
        self.emit(    "previous_loc_first = static_cast<uint32_t>(first);", 2)
        self.emit(    "Location loc;", 2)
        self.emit(    "loc.first = static_cast<uint32_t>(first) + offset;", 2)
        self.emit(    "loc.last = static_cast<uint32_t>(last) + offset;", 2)
        self.emit(    "return loc;", 2)
        self.emit(  "}", 1)
        self.emit(  "decltype(SymbolTable::counter) symtab_counter_from_serialized(uint64_t counter) {", 1)
        self.emit(    "if (counter > std::numeric_limits<decltype(SymbolTable::counter)>::max()) {", 2)
        self.emit(      'throw LCompilersException("Symbol table counter out of range in deserialization");', 3)
        self.emit(    "}", 2)
        self.emit(    "return static_cast<decltype(SymbolTable::counter)>(counter);", 2)
        self.emit(  "}", 1)
        self.emit_deserialize_node();
        self.mod = mod
        super(DeserializationVisitorVisitor, self).visitModule(mod)
        self.emit("};")

    def visitType(self, tp):
        super(DeserializationVisitorVisitor, self).visitType(tp, tp.name)

    def visitSum(self, sum, *args):
        assert isinstance(sum, asdl.Sum)
        if is_simple_sum(sum):
            self.emit("%sType deserialize_%s() {" % (args[0], args[0]), 1)
            self.emit(  'uint8_t t = self().read_int8();', 2)
            self.emit(  '%sType ty = static_cast<%sType>(t);' % (args[0], args[0]), 2)
            self.emit(  'return ty;', 2)
            self.emit("}", 1)
        else:
            for tp in sum.types:
                self.visit(tp, *args)
            self.emit("%s_t* deserialize_%s() {" % (subs["mod"], args[0]), 1)
            self.emit(  'uint8_t t = self().read_int8();', 2)
            self.emit(  '%s::%sType ty = static_cast<%s::%sType>(t);' % (subs["MOD"], args[0],
                subs["MOD"], args[0]), 2)
            self.emit(  'switch (ty) {', 2)
            for tp in sum.types:
                self.emit(    'case (%s::%sType::%s) : return self().deserialize_%s();' \
                    % (subs["MOD"], args[0], tp.name, tp.name), 3)
            self.emit(    'default : throw LCompilersException("Unknown type in deserialize_%s()");' % args[0], 3)
            self.emit(  '}', 2)
            self.emit(  'throw LCompilersException("Switch statement above was not exhaustive.");', 2)

            self.emit("}", 1)

    def emit_deserialize_node(self):
        name = "node"
        self.emit("%s_t* deserialize_%s() {" % (subs["mod"], name), 1)
        self.emit(  'uint8_t t = self().read_int8();', 2)
        self.emit(  '%s::%sType ty = static_cast<%s::%sType>(t);' % (subs["MOD"], subs["mod"],
            subs["MOD"], subs["mod"]), 2)
        self.emit(  'switch (ty) {', 2)
        for tp in sums:
            self.emit(    'case (%s::%sType::%s) : return self().deserialize_%s();' \
                % (subs["MOD"], subs["mod"], tp, tp), 3)
        self.emit(    'default : throw LCompilersException("Unknown type in deserialize_%s()");' % name, 3)
        self.emit(  '}', 2)
        self.emit(  'throw LCompilersException("Switch statement above was not exhaustive.");', 2)
        self.emit(  '}', 1)

    def visitProduct(self, prod, name):
        self.emit("%s_t deserialize_%s() {" % (name, name), 1)
        self.emit(  '%s_t x;' % (name), 2)
        self.emit(  'x.loc = read_location();', 2)
        for field in serialization_fields(name, prod.fields):
            if field.seq:
                assert not field.opt
                assert field.type not in simple_sums
                if field.type in asdl.builtin_types:
                    if field.type == "identifier":
                        self.emit('{', 2)
                        self.emit('uint64_t n = self().read_int64();', 3)
                        self.emit("Vec<char*> v;", 3)
                        self.emit("v.reserve(al, n);", 3)
                        self.emit("for (uint64_t i=0; i<n; i++) {", 3)
                        self.emit("v.push_back(al, self().read_cstring());", 4)
                        self.emit('}', 3)
                        self.emit('x.m_%s = v.p;' % (field.name), 3)
                        self.emit('x.n_%s = v.n;' % (field.name), 3)
                        self.emit('}', 2)
                    else:
                        assert False
                else:
                    self.emit('{', 2)
                    self.emit('uint64_t n = self().read_int64();', 3)
                    if field.type in products:
                        self.emit("Vec<%s_t> v;" % (field.type), 3)
                    else:
                        self.emit("Vec<%s_t*> v;" % (field.type), 3)
                    self.emit("v.reserve(al, n);", 3)
                    self.emit("for (uint64_t i=0; i<n; i++) {", 3)
                    if field.type in products:
                        self.emit("v.push_back(al, self().deserialize_%s());" \
                             % (field.type), 4)
                    elif field.type == "symbol":
                        self.emit("v.push_back(al, self().read_symbol());", 4)
                    else:
                        self.emit("v.push_back(al, down_cast<%s_t>(self().deserialize_%s()));" % (field.type, field.type), 4)
                    self.emit('}', 3)
                    self.emit('x.m_%s = v.p;' % (field.name), 3)
                    self.emit('x.n_%s = v.n;' % (field.name), 3)
                    self.emit('}', 2)
            else:
                self.emit('{', 2)
                if field.opt:
                    self.emit("bool present=self().read_bool();", 3)
                if field.type in asdl.builtin_types:
                    if field.type == "identifier":
                        rhs = "self().read_cstring()"
                    elif field.type == "string":
                        rhs = "self().read_cstring()"
                    elif field.type == "int":
                        rhs = "self().read_int64()"
                    elif field.type == "bool":
                        rhs = "self().read_bool()"
                    else:
                        print(field.type)
                        assert False
                elif field.type in simple_sums:
                    rhs = "deserialize_%s()" % (field.type)
                else:
                    assert field.type not in products
                    if field.type == "symbol":
                        rhs = "self().read_symbol()"
                    else:
                        # self() so a derived visitor's deserialize_ttype
                        # (module-file type interning) is reached. A direct
                        # call would bind to this base method.
                        rhs = "down_cast<%s_t>(self().deserialize_%s())" % (
                            field.type, field.type)
                if field.opt:
                    self.emit('if (present) {', 3)
                self.emit('x.m_%s = %s;' % (field.name, rhs), 4)
                if field.opt:
                    self.emit('} else {', 3)
                    self.emit(  'x.m_%s = nullptr;' % (field.name), 4)
                    self.emit('}', 3)
                self.emit('}', 2)
        self.emit(  'return x;', 2)
        self.emit("}", 1)

    def visitConstructor(self, cons, _):
        name = cons.name
        self.emit("%s_t* deserialize_%s() {" % (subs["mod"], name), 1)
        lines = []
        # Maps a field name to the `make_<Node>_t()` arguments it contributes.
        # Fields are read in wire order but passed in ASDL order, which are not
        # necessarily the same (see serialization_overrides).
        field_args = {}
        for f in serialization_fields(name, cons.fields):
            #type_ = convert_type(f.type, f.seq, f.opt, self.mod.name.lower())
            custom = serialization_override(name, f.name, "read")
            if custom is not None:
                lines.append(custom)
                field_args[f.name] = ["m_%s" % f.name]
                continue
            if f.seq:
                seq = "size_t n_%s; // Sequence" % f.name
                self.emit("%s" % seq, 2)
            else:
                seq = ""
            if f.seq:
                assert f.type not in self.data.simple_types
                if f.type not in asdl.builtin_types:
                    lines.append("n_%s = self().read_int64();" % (f.name))
                    if f.type in products:
                        lines.append("Vec<%s_t> v_%s;" % (f.type, f.name))
                    else:
                        lines.append("Vec<%s_t*> v_%s;" % (f.type, f.name))
                    lines.append("v_%s.reserve(al, n_%s);" % (f.name, f.name))
                    lines.append("for (size_t i=0; i<n_%s; i++) {" % (f.name))
                    if f.type in products:
                        lines.append("    v_%s.push_back(al, self().deserialize_%s());" % (f.name, f.type))
                    else:
                        if f.type == "symbol":
                            lines.append("    v_%s.push_back(al, self().read_symbol());" % (f.name))
                        else:
                            lines.append("    v_%s.push_back(al, %s::down_cast<%s::%s_t>(self().deserialize_%s()));" % (f.name,
                                subs["MOD"], subs["MOD"], f.type, f.type))
                    lines.append("}")
                else:
                    if f.type == "node":
                        lines.append("n_%s = self().read_int64();" % (f.name))
                        lines.append("Vec<%s_t*> v_%s;" % (subs["mod"], f.name))
                        lines.append("v_%s.reserve(al, n_%s);" % (f.name, f.name))
                        lines.append("for (size_t i=0; i<n_%s; i++) {" % (f.name))
                        lines.append("    v_%s.push_back(al, self().deserialize_node());" % (f.name))
                        lines.append("}")
                    elif f.type == "identifier":
                        lines.append("n_%s = self().read_int64();" % (f.name))
                        lines.append("Vec<char*> v_%s;" % (f.name))
                        lines.append("v_%s.reserve(al, n_%s);" % (f.name, f.name))
                        lines.append("for (size_t i=0; i<n_%s; i++) {" % (f.name))
                        lines.append("    v_%s.push_back(al, self().read_cstring());" % (f.name))
                        lines.append("}")
                    else:
                        print(f.type)
                        assert False
                field_args[f.name] = ["v_%s.p" % (f.name), "v_%s.n" % (f.name)]
            else:
                # if builtin or simple types, handle appropriately
                if f.type in asdl.builtin_types:
                    if f.type == "identifier":
                        lines.append("char *m_%s;" % (f.name))
                        if f.opt:
                            lines.append("bool m_%s_present = self().read_bool();" \
                                % f.name)
                            lines.append("if (m_%s_present) {" % f.name)
                        lines.append("m_%s = self().read_cstring();" % (f.name))
                        if f.opt:
                            lines.append("} else {")
                            lines.append("m_%s = nullptr;" % (f.name))
                            lines.append("}")
                        field_args[f.name] = ["m_%s" % (f.name)]
                    elif f.type == "string":
                        lines.append("char *m_%s;" % (f.name))
                        if f.opt:
                            lines.append("bool m_%s_present = self().read_bool();" \
                                % f.name)
                            lines.append("if (m_%s_present) {" % f.name)
                        lines.append("m_%s = self().read_cstring();" % (f.name))
                        if f.opt:
                            lines.append("} else {")
                            lines.append("m_%s = nullptr;" % (f.name))
                            lines.append("}")
                        field_args[f.name] = ["m_%s" % (f.name)]
                    elif f.type == "int":
                        assert not f.opt
                        lines.append("int64_t m_%s = self().read_int64();" % (f.name))
                        field_args[f.name] = ["m_%s" % (f.name)]
                    elif f.type == "float":
                        assert not f.opt
                        lines.append("double m_%s = self().read_float64();" % (f.name))
                        field_args[f.name] = ["m_%s" % (f.name)]
                    elif f.type == "bool":
                        assert not f.opt
                        lines.append("bool m_%s = self().read_bool();" % (f.name))
                        field_args[f.name] = ["m_%s" % (f.name)]
                    elif f.type == "symbol_table":
                        assert not f.opt
                        # TODO: read the symbol table:
                        field_args[f.name] = ["m_%s" % (f.name)]
                        lines.append("uint64_t m_%s_counter = self().read_int64();" % (f.name))
                        if f.name == "parent_symtab":
                            # If this fails, it means we are referencing a
                            # symbol table that was not constructed yet. If
                            # that ever happens, we would have to remember
                            # this and come back later to fix the pointer.
                            lines.append("LCOMPILERS_ASSERT(id_symtab_map.find(m_%s_counter) != id_symtab_map.end());" % f.name)
                            lines.append("SymbolTable *m_%s = id_symtab_map[m_%s_counter];" % (f.name, f.name))
                        else:
                            # We construct a new table. It should not
                            # be present:
                            lines.append("LCOMPILERS_ASSERT(id_symtab_map.find(m_%s_counter) == id_symtab_map.end());" % f.name)
                            lines.append("SymbolTable *m_%s = al.make_new<SymbolTable>(nullptr);" % (f.name))
                            lines.append("if (load_symtab_id) m_%s->counter = symtab_counter_from_serialized(m_%s_counter);" % (f.name, f.name))
                            lines.append("id_symtab_map[m_%s_counter] = m_%s;" % (f.name, f.name))
                            lines.append("{")
                            lines.append("    size_t n = self().read_int64();")
                            lines.append("    for (size_t i=0; i<n; i++) {")
                            lines.append("        std::string name = self().read_string();")
                            lines.append("        symbol_t *sym = down_cast<symbol_t>(deserialize_symbol());")
                            lines.append("        self().symtab_insert_symbol(*m_%s, name, sym);" % f.name)
                            lines.append("    }")
                            lines.append("}")
                    elif f.type == "void":
                        lines.append("void *m_%s = self().read_void(m_n_data);" % (f.name))
                        field_args[f.name] = ["m_%s" % (f.name)]
                    elif f.type == "location":
                        lines.append("Location* m_%s;"% f.name)
                        lines.append("m_%s = al.make_new<Location>();"% f.name)
                        lines.append("m_%s->first = read_location_position(0);"% f.name)
                        lines.append("m_%s->last = read_location_position(0);"% f.name)
                        field_args[f.name] = ["m_%s" % (f.name)]
                    else:
                        print(f.type)
                        assert False
                else:
                    if f.type in products:
                        if f.opt:
                            lines.append("%s::%s_t *m_%s = nullptr;" %
                                (subs["MOD"], f.type, f.name))
                            lines.append("if (self().read_bool()) {")
                            lines.append("    m_%s = al.make_new<%s::%s_t>();" %
                                (f.name, subs["MOD"], f.type))
                            lines.append("    *m_%s = self().deserialize_%s();" %
                                (f.name, f.type))
                            lines.append("}")
                        else:
                            lines.append("%s::%s_t m_%s = self().deserialize_%s();" % (subs["MOD"], f.type, f.name, f.type))
                    else:
                        if f.type in simple_sums:
                            assert not f.opt
                            lines.append("%s::%sType m_%s = self().deserialize_%s();" % (subs["MOD"],
                                f.type, f.name, f.type))
                        else:
                            lines.append("%s::%s_t *m_%s;" % (subs["MOD"],
                                f.type, f.name))
                            if f.opt:
                                lines.append("if (self().read_bool()) {")
                            if f.type == "symbol":
                                if name == "ExternalSymbol":
                                    lines.append("// We skip the symbol for ExternalSymbol")
                                    lines.append("m_%s = nullptr;" % (f.name))
                                else:
                                    lines.append("m_%s = self().read_symbol();" % (f.name))
                            else:
                                lines.append("m_%s = %s::down_cast<%s::%s_t>(self().deserialize_%s());" % (
                                    f.name, subs["MOD"], subs["MOD"], f.type, f.type))
                            if f.opt:
                                lines.append("} else {")
                                lines.append("m_%s = nullptr;" % f.name)
                                lines.append("}")
                    field_args[f.name] = ["m_%s" % (f.name)]

        self.emit(    'Location loc = read_location();', 2)
        for line in lines:
            self.emit(line, 2)
        args = ["al", "loc"]
        for f in cons.fields:
            args.extend(field_args[f.name])
        self.emit(    'return %s::make_%s_t(%s);' % (subs["MOD"], name, ", ".join(args)), 2)
        self.emit("}", 1)

class TypeInternVisitor(ASDLVisitor):
    """Generates the structural hash, equality and copy of `ttype` nodes used
    by the type table (asr_type_table.cpp).

    A type is interned when everything it contains is a value: its child types
    are interned, and each expression in it is absent or an IntegerConstant.
    Such a type is never rewritten in place, so equal types can share one
    node. A type with any other expression (such as a dimension that names a
    variable) is allocated per occurrence, as before."""

    # A procedure's signature is changed in place as the procedure is
    # analyzed (its ABI, deftype and argument types), and is rarely equal to
    # another one, so it is not interned. Its argument types are.
    not_interned = {"FunctionType"}

    def visitModule(self, mod):
        self.mod = mod
        self.cons = []
        super(TypeInternVisitor, self).visitModule(mod)
        self.emit_helpers()
        self.emit_switch("bool", "ttype_internable", "const ttype_t *t",
            self.internable)
        self.emit_switch("uint64_t", "ttype_intern_hash", "const ttype_t *t",
            self.hash)
        self.emit_switch("bool", "ttype_intern_equal_same_kind",
            "const ttype_t *t, const ttype_t *u", self.equal)
        self.emit("inline bool ttype_intern_equal(const ttype_t *t, "
            "const ttype_t *u) {")
        self.emit("return t->type == u->type && "
            "ttype_intern_equal_same_kind(t, u);", 1)
        self.emit("}")
        self.emit("")
        self.emit_switch("ttype_t*", "ttype_intern_copy",
            "Allocator &al, const ttype_t *t", self.copy)
        self.emit_switch("ttype_t*", "ttype_heap_copy",
            "Allocator &al, const ttype_t *t", self.heap_copy)
        self.emit_switch("ttype_t*", "ttype_mutable_copy_impl",
            "Allocator &al, const ttype_t *t", self.mutable_copy)
        self.emit_intern_tree()

    def visitType(self, tp):
        if tp.name == "ttype":
            for cons in tp.value.types:
                self.cons.append(cons)

    def check_field(self, cons, f):
        known = {"ttype", "expr", "dimension", "symbol", "identifier",
            "string", "int", "bool"}
        if f.type in known or f.type in simple_sums:
            return
        raise Exception("TypeInternVisitor: unsupported field %s.%s of type %s"
            % (cons.name, f.name, f.type))

    def emit_helpers(self):
        self.emit("// Hash combination for interned types (FxHash-like).")
        self.emit("inline uint64_t intern_mix(uint64_t h, uint64_t v) {")
        self.emit("return (((h << 5) | (h >> 59)) ^ v) * 0x517cc1b727220a95ULL;", 1)
        self.emit("}")
        self.emit("")
        self.emit("inline uint64_t intern_hash_str(const char *s) {")
        self.emit("if (s == nullptr) return 0x9e3779b97f4a7c15ULL;", 1)
        self.emit("uint64_t h = 0xcbf29ce484222325ULL;", 1)
        self.emit("for (; *s; s++) h = (h ^ (unsigned char)*s) * 0x100000001b3ULL;", 1)
        self.emit("return h;", 1)
        self.emit("}")
        self.emit("")
        self.emit("inline bool intern_str_equal(const char *a, const char *b) {")
        self.emit("if (a == nullptr || b == nullptr) return a == b;", 1)
        self.emit("return std::strcmp(a, b) == 0;", 1)
        self.emit("}")
        self.emit("")
        self.emit("inline char* intern_str_copy(Allocator &al, const char *s) {")
        self.emit("if (s == nullptr) return nullptr;", 1)
        self.emit("size_t n = std::strlen(s) + 1;", 1)
        self.emit("char *r = al.allocate<char>(n);", 1)
        self.emit("std::memcpy(r, s, n);", 1)
        self.emit("return r;", 1)
        self.emit("}")
        self.emit("")
        self.emit("// An expression an interned type may hold: absent, or an "
            "integer constant")
        self.emit("// of an interned type.")
        self.emit("inline bool intern_expr_ok(const expr_t *e) {")
        self.emit("if (e == nullptr) return true;", 1)
        self.emit("if (e->type != exprType::IntegerConstant) return false;", 1)
        self.emit("const ttype_t *t = ((const IntegerConstant_t*)e)->m_type;", 1)
        self.emit("if (t == nullptr || t->intern_id == 0) return false;", 1)
        self.emit("if (t->type == ttypeType::Integer && ((const Integer_t*)t)->m_kind == 16) return false;", 1)
        self.emit("return true;", 1)
        self.emit("}")
        self.emit("")
        self.emit("inline uint64_t intern_expr_hash(const expr_t *e) {")
        self.emit("if (e == nullptr) return 0x2545f4914f6cdd1dULL;", 1)
        self.emit("const IntegerConstant_t *c = (const IntegerConstant_t*)e;", 1)
        self.emit("uint64_t h = intern_mix(0x27d4eb2f165667c5ULL, (uint64_t)c->m_n);", 1)
        self.emit("h = intern_mix(h, (uint64_t)(uintptr_t)c->m_type);", 1)
        self.emit("return intern_mix(h, (uint64_t)c->m_intboz_type);", 1)
        self.emit("}")
        self.emit("")
        self.emit("inline bool intern_expr_equal(const expr_t *a, const expr_t *b) {")
        self.emit("if (a == nullptr || b == nullptr) return a == b;", 1)
        self.emit("const IntegerConstant_t *x = (const IntegerConstant_t*)a;", 1)
        self.emit("const IntegerConstant_t *y = (const IntegerConstant_t*)b;", 1)
        self.emit("return x->m_n == y->m_n && x->m_type == y->m_type", 1)
        self.emit("&& x->m_intboz_type == y->m_intboz_type;", 2)
        self.emit("}")
        self.emit("")
        self.emit("inline expr_t* intern_expr_copy(Allocator &al, const expr_t *e) {")
        self.emit("if (e == nullptr) return nullptr;", 1)
        self.emit("const IntegerConstant_t *c = (const IntegerConstant_t*)e;", 1)
        self.emit("return (expr_t*)make_IntegerConstant_t(al, e->base.loc, c->m_n,", 1)
        self.emit("c->m_type, c->m_intboz_type);", 2)
        self.emit("}")
        self.emit("")

    def emit_switch(self, ret, fname, params, body):
        self.emit("inline %s %s(%s) {" % (ret, fname, params))
        self.emit("switch (t->type) {", 1)
        for cons in self.cons:
            for f in cons.fields:
                self.check_field(cons, f)
            self.emit("case ttypeType::%s: {" % cons.name, 2)
            # Not every body reads the fields of the node.
            self.emit("const %s_t *x = (const %s_t*)t;" % (cons.name,
                cons.name), 3)
            self.emit("(void)x;", 3)
            if "const ttype_t *u" in params:
                self.emit("const %s_t *y = (const %s_t*)u;" % (cons.name,
                    cons.name), 3)
                self.emit("(void)y;", 3)
            body(cons)
            self.emit("}", 2)
        self.emit("}", 1)
        self.emit('throw LCompilersException("%s: unknown type");' % fname, 1)
        self.emit("}")
        self.emit("")

    def internable(self, cons):
        if cons.name in self.not_interned:
            self.emit("return false;", 3)
            return
        conds = []
        for f in cons.fields:
            m = "x->m_%s" % f.name
            if f.type == "ttype":
                if f.seq:
                    # A placeholder may give a count without the array.
                    conds.append("(x->n_%s == 0 || %s != nullptr)" % (f.name, m))
                    conds.append("std::all_of(%s, %s + x->n_%s, "
                        "[](ttype_t *c) { return c != nullptr && c->intern_id != 0; })"
                        % (m, m, f.name))
                elif f.opt:
                    conds.append("(%s == nullptr || %s->intern_id != 0)" % (m, m))
                else:
                    conds.append("(%s != nullptr && %s->intern_id != 0)" % (m, m))
            elif f.type == "expr":
                assert not f.seq
                conds.append("intern_expr_ok(%s)" % m)
            elif f.type == "dimension":
                assert f.seq
                conds.append("(x->n_%s == 0 || %s != nullptr)" % (f.name, m))
                conds.append("std::all_of(%s, %s + x->n_%s, "
                    "[](const dimension_t &d) { return intern_expr_ok(d.m_start) "
                    "&& intern_expr_ok(d.m_length); })" % (m, m, f.name))
        if conds:
            self.emit("return %s;" % "\n                && ".join(conds), 3)
        else:
            self.emit("return true;", 3)

    def hash(self, cons):
        self.emit("uint64_t h = intern_mix(0, (uint64_t)ttypeType::%s);"
            % cons.name, 3)
        for f in cons.fields:
            m = "x->m_%s" % f.name
            if f.seq:
                self.emit("h = intern_mix(h, (uint64_t)x->n_%s);" % f.name, 3)
                self.emit("for (size_t i = 0; i < x->n_%s; i++) {" % f.name, 3)
                if f.type in ("ttype", "symbol"):
                    self.emit("h = intern_mix(h, (uint64_t)(uintptr_t)%s[i]);" % m, 4)
                elif f.type == "dimension":
                    self.emit("h = intern_mix(h, intern_expr_hash(%s[i].m_start));" % m, 4)
                    self.emit("h = intern_mix(h, intern_expr_hash(%s[i].m_length));" % m, 4)
                elif f.type in ("identifier", "string"):
                    self.emit("h = intern_mix(h, intern_hash_str(%s[i]));" % m, 4)
                else:
                    raise Exception("unsupported sequence %s.%s" % (cons.name, f.name))
                self.emit("}", 3)
            elif f.type in ("ttype", "symbol"):
                self.emit("h = intern_mix(h, (uint64_t)(uintptr_t)%s);" % m, 3)
            elif f.type == "expr":
                self.emit("h = intern_mix(h, intern_expr_hash(%s));" % m, 3)
            elif f.type in ("identifier", "string"):
                self.emit("h = intern_mix(h, intern_hash_str(%s));" % m, 3)
            else:
                self.emit("h = intern_mix(h, (uint64_t)%s);" % m, 3)
        self.emit("return h;", 3)

    def equal(self, cons):
        for f in cons.fields:
            a = "x->m_%s" % f.name
            b = "y->m_%s" % f.name
            if f.seq:
                self.emit("if (x->n_%s != y->n_%s) return false;" % (f.name,
                    f.name), 3)
                self.emit("for (size_t i = 0; i < x->n_%s; i++) {" % f.name, 3)
                if f.type in ("ttype", "symbol"):
                    self.emit("if (%s[i] != %s[i]) return false;" % (a, b), 4)
                elif f.type == "dimension":
                    self.emit("if (!intern_expr_equal(%s[i].m_start, %s[i].m_start)"
                        " || !intern_expr_equal(%s[i].m_length, %s[i].m_length))"
                        " return false;" % (a, b, a, b), 4)
                elif f.type in ("identifier", "string"):
                    self.emit("if (!intern_str_equal(%s[i], %s[i])) return false;"
                        % (a, b), 4)
                self.emit("}", 3)
            elif f.type == "expr":
                self.emit("if (!intern_expr_equal(%s, %s)) return false;" % (a, b), 3)
            elif f.type in ("identifier", "string"):
                self.emit("if (!intern_str_equal(%s, %s)) return false;" % (a, b), 3)
            else:
                self.emit("if (%s != %s) return false;" % (a, b), 3)
        self.emit("return true;", 3)

    def copy(self, cons):
        self.emit("%s_t *n = al.make_new<%s_t>(*x);" % (cons.name, cons.name), 3)
        for f in cons.fields:
            m = "n->m_%s" % f.name
            if f.seq:
                elem = {"ttype": "ttype_t*", "symbol": "symbol_t*",
                    "dimension": "dimension_t", "identifier": "char*",
                    "string": "char*"}[f.type]
                self.emit("%s = al.allocate<%s>(x->n_%s);" % (m, elem, f.name), 3)
                self.emit("for (size_t i = 0; i < x->n_%s; i++) {" % f.name, 3)
                if f.type == "dimension":
                    self.emit("%s[i] = x->m_%s[i];" % (m, f.name), 4)
                    self.emit("%s[i].m_start = intern_expr_copy(al, x->m_%s[i].m_start);"
                        % (m, f.name), 4)
                    self.emit("%s[i].m_length = intern_expr_copy(al, x->m_%s[i].m_length);"
                        % (m, f.name), 4)
                elif f.type in ("identifier", "string"):
                    self.emit("%s[i] = intern_str_copy(al, x->m_%s[i]);" % (m, f.name), 4)
                else:
                    self.emit("%s[i] = x->m_%s[i];" % (m, f.name), 4)
                self.emit("}", 3)
            elif f.type == "expr":
                self.emit("%s = intern_expr_copy(al, x->m_%s);" % (m, f.name), 3)
            elif f.type in ("identifier", "string"):
                self.emit("%s = intern_str_copy(al, x->m_%s);" % (m, f.name), 3)
        self.emit("return (ttype_t*)n;", 3)

    def mutable_copy(self, cons):
        # Like heap_copy, but with arrays of its own, so that an element of
        # one can be set without changing the type it was copied from.
        self.emit("%s_t *n = al.make_new<%s_t>(*x);" % (cons.name, cons.name), 3)
        self.emit("n->base.intern_id = 0;", 3)
        self.emit("n->base.intern_hash = 0;", 3)
        for f in cons.fields:
            if f.seq:
                m = "n->m_%s" % f.name
                elem = {"ttype": "ttype_t*", "symbol": "symbol_t*",
                    "dimension": "dimension_t", "identifier": "char*",
                    "string": "char*"}[f.type]
                self.emit("if (x->m_%s != nullptr) {" % f.name, 3)
                self.emit("%s = al.allocate<%s>(x->n_%s);" % (m, elem, f.name), 4)
                self.emit("std::copy(x->m_%s, x->m_%s + x->n_%s, %s);"
                    % (f.name, f.name, f.name, m), 4)
                self.emit("}", 3)
        self.emit("return (ttype_t*)n;", 3)

    def emit_intern_tree(self):
        self.emit("inline ttype_t* ttype_intern_tree_impl(Allocator &al, ttype_t *t,")
        self.emit("ttype_t* (*intern_node)(Allocator&, ttype_t*));", 2)
        self.emit("")
        self.emit("// The type of an integer constant in a type is interned, so that the")
        self.emit("// type holding it can be. The new type is equal to the old one.")
        self.emit("inline void intern_tree_expr(Allocator &al, expr_t *e,")
        self.emit("ttype_t* (*intern_node)(Allocator&, ttype_t*)) {", 2)
        self.emit("if (e == nullptr || e->type != exprType::IntegerConstant) return;", 1)
        self.emit("IntegerConstant_t *c = (IntegerConstant_t*)e;", 1)
        self.emit("ttype_t *u = ttype_intern_tree_impl(al, c->m_type, intern_node);", 1)
        self.emit("if (u != c->m_type) c->m_type = u;", 1)
        self.emit("}")
        self.emit("")
        self.emit("// Interns the child types of the mutable node `t`, then `t`.")
        self.emit("inline ttype_t* ttype_intern_tree_impl(Allocator &al, ttype_t *t,")
        self.emit("ttype_t* (*intern_node)(Allocator&, ttype_t*)) {", 2)
        self.emit("if (t == nullptr || t->intern_id != 0) return t;", 1)
        self.emit("switch (t->type) {", 1)
        for cons in self.cons:
            fields = [f for f in cons.fields
                if f.type in ("ttype", "expr", "dimension")]
            self.emit("case ttypeType::%s: {" % cons.name, 2)
            if fields:
                self.emit("%s_t *x = (%s_t*)t;" % (cons.name, cons.name), 3)
            for f in fields:
                m = "x->m_%s" % f.name
                if f.type == "expr":
                    assert not f.seq
                    self.emit("intern_tree_expr(al, %s, intern_node);" % m, 3)
                elif f.type == "dimension":
                    assert f.seq
                    self.emit("for (size_t i = 0; %s != nullptr && i < x->n_%s; i++) {"
                        % (m, f.name), 3)
                    self.emit("intern_tree_expr(al, %s[i].m_start, intern_node);" % m, 4)
                    self.emit("intern_tree_expr(al, %s[i].m_length, intern_node);" % m, 4)
                    self.emit("}", 3)
                elif f.seq:
                    # A placeholder may give a count without the array.
                    self.emit("for (size_t i = 0; %s != nullptr && i < x->n_%s; i++) {"
                        % (m, f.name), 3)
                    self.emit("ttype_t *c = ttype_intern_tree_impl(al, %s[i], intern_node);" % m, 4)
                    # The array may be shared with the node this one was
                    # copied from, so it is written only when it changes.
                    self.emit("if (c != %s[i]) %s[i] = c;" % (m, m), 4)
                    self.emit("}", 3)
                else:
                    self.emit("%s = ttype_intern_tree_impl(al, %s, intern_node);" % (m, m), 3)
            self.emit("break;", 3)
            self.emit("}", 2)
        self.emit("}", 1)
        self.emit("return intern_node(al, t);", 1)
        self.emit("}")
        self.emit("")

    def heap_copy(self, cons):
        self.emit("%s_t *n = al.make_new<%s_t>(*x);" % (cons.name, cons.name), 3)
        self.emit("n->base.intern_id = 0;", 3)
        self.emit("n->base.intern_hash = 0;", 3)
        self.emit("return (ttype_t*)n;", 3)


class ExprTypeVisitor(ASDLVisitor):

    def __init__(self, stream, data):
        self.replace_expr = []
        self.is_expr = False
        self.is_product = False
        self.field_cases = []
        super(ExprTypeVisitor, self).__init__(stream, data)

    def emit(self, line, level=0, new_line=True):
        indent = "    "*level
        self.stream.write(indent + line)
        if new_line:
            self.stream.write("\n")

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Expression Type (`expr_type`) visitor")
        self.emit("""\
static inline ASR::ttype_t* expr_type0(const ASR::expr_t *f)
{
    LCOMPILERS_ASSERT(f != nullptr);
    switch (f->type) {""")

        super(ExprTypeVisitor, self).visitModule(mod)

        self.emit("""        default : throw LCompilersException("Not implemented");
    }
}

// The field of `f` that holds its type, or nullptr if the type is not stored
// in `f` (a Var takes it from its symbol). Types are shared, so a type is
// changed by storing a new one here.
static inline ASR::ttype_t** expr_type_field(ASR::expr_t *f)
{
    LCOMPILERS_ASSERT(f != nullptr);
    switch (f->type) {""")
        for line in self.field_cases:
            self.emit(line, 2)
        self.emit("""        default : return nullptr;
    }
}
""")

    def visitType(self, tp):
        if not (isinstance(tp.value, asdl.Sum) and
                is_simple_sum(tp.value)):
            super(ExprTypeVisitor, self).visitType(tp, tp.name)

    def visitSum(self, sum, *args):
        self.is_expr = args[0] == 'expr'
        if self.is_expr:
            for tp in sum.types:
                self.visit(tp, *args)

    def visitProduct(self, prod, name):
        pass

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields)

    def make_visitor(self, name, fields):
        if name == "Var":
            self.emit("""case ASR::exprType::%s: {
            ASR::symbol_t *s = ((ASR::%s_t*)f)->m_v;
            if (s->type == ASR::symbolType::ExternalSymbol) {
                ASR::ExternalSymbol_t *e = ASR::down_cast<ASR::ExternalSymbol_t>(s);
                LCOMPILERS_ASSERT(e->m_external);
                LCOMPILERS_ASSERT(!ASR::is_a<ASR::ExternalSymbol_t>(*e->m_external));
                s = e->m_external;
            }
            if (s->type == ASR::symbolType::Function) {
                return ASR::down_cast<ASR::Function_t>(s)->m_function_signature;
            } else if( s->type == ASR::symbolType::Variable ) {
                return ASR::down_cast<ASR::Variable_t>(s)->m_type;
            } else if( s->type == ASR::symbolType::Struct ) {
                return ASR::down_cast<ASR::Struct_t>(s)->m_struct_signature;
            } else {
                // ICE: only Function and Variable have types, this symbol
                // does not have a type
                LCOMPILERS_ASSERT_MSG(false, std::to_string(s->type));
            }
            return nullptr;
        }""" \
                    % (name, name), 2, new_line=False)
        elif name == "OverloadedBinOp":
            self.emit("case ASR::exprType::%s: { return expr_type0(((ASR::%s_t*)f)->m_overloaded); }"\
                    % (name, name), 2, new_line=False)
        else:
            self.emit("case ASR::exprType::%s: { return ((ASR::%s_t*)f)->m_type; }"\
                    % (name, name), 2, new_line=False)
            self.field_cases.append(
                "case ASR::exprType::%s: { return &((ASR::%s_t*)f)->m_type; }"
                % (name, name))
        self.emit("")

    def visitField(self, field):
        pass

class ExprValueVisitor(ASDLVisitor):

    def __init__(self, stream, data):
        self.replace_expr = []
        self.is_expr = False
        self.is_product = False
        super(ExprValueVisitor, self).__init__(stream, data)

    def emit(self, line, level=0, new_line=True):
        indent = "    "*level
        self.stream.write(indent + line)
        if new_line:
            self.stream.write("\n")

    def visitModule(self, mod):
        self.emit("/" + "*"*78 + "/")
        self.emit("// Expression Value (`expr_value`) visitor")
        self.emit("""\
static inline ASR::expr_t* expr_value0(ASR::expr_t *f)
{
    LCOMPILERS_ASSERT(f != nullptr);
    switch (f->type) {""")

        super(ExprValueVisitor, self).visitModule(mod)

        self.emit("""        default : throw LCompilersException("Not implemented");
    }
}
""")

    def visitType(self, tp):
        if not (isinstance(tp.value, asdl.Sum) and
                is_simple_sum(tp.value)):
            super(ExprValueVisitor, self).visitType(tp, tp.name)

    def visitSum(self, sum, *args):
        self.is_expr = args[0] == 'expr'
        if self.is_expr:
            for tp in sum.types:
                self.visit(tp, *args)

    def visitProduct(self, prod, name):
        pass

    def visitConstructor(self, cons, _):
        self.make_visitor(cons.name, cons.fields)

    def make_visitor(self, name, fields):
        if name == "Var":
            self.emit("""case ASR::exprType::%s: {
            ASR::symbol_t *s = ((ASR::%s_t*)f)->m_v;
            if (s->type == ASR::symbolType::ExternalSymbol) {
                ASR::ExternalSymbol_t *e = ASR::down_cast<ASR::ExternalSymbol_t>(s);
                LCOMPILERS_ASSERT(!ASR::is_a<ASR::ExternalSymbol_t>(*e->m_external));
                s = e->m_external;
            }
            if( ASR::is_a<ASR::Function_t>(*s) || ASR::is_a<ASR::Struct_t>(*s) ||
                ASR::down_cast<ASR::Variable_t>(s)->m_storage !=
                ASR::storage_typeType::Parameter ) {
                return nullptr;
            }
            return ASR::down_cast<ASR::Variable_t>(s)->m_value;
        }""" \
                    % (name, name), 2, new_line=False)
        elif name.endswith("Constant") or name == "CompilerOptions":
            self.emit("case ASR::exprType::%s: { return f; }"\
                    % (name), 2, new_line=False)
        else:
            self.emit("case ASR::exprType::%s: { return ((ASR::%s_t*)f)->m_value; }"\
                    % (name, name), 2, new_line=False)
        self.emit("")

    def visitField(self, field):
        pass

class ASDLData(object):

    def __init__(self, tree):
        simple_types = set()
        prod_simple = set()
        field_masks = {}
        required_masks = {}
        optional_masks = {}
        cons_attributes = {}
        def add_masks(fields, node):
            required_mask = 0
            optional_mask = 0
            for i, field in enumerate(fields):
                flag = 1 << i
                if field not in field_masks:
                    field_masks[field] = flag
                else:
                    assert field_masks[field] == flag
                if field.opt:
                    optional_mask |= flag
                else:
                    required_mask |= flag
            required_masks[node] = required_mask
            optional_masks[node] = optional_mask
        for tp in tree.dfns:
            if isinstance(tp.value, asdl.Sum):
                sum = tp.value
                if is_simple_sum(sum):
                    simple_types.add(tp.name)
                else:
                    attrs = [field for field in sum.attributes]
                    for cons in sum.types:
                        add_masks(attrs + cons.fields, cons)
                        cons_attributes[cons] = attrs
            else:
                prod = tp.value
                prod_simple.add(tp.name)
                add_masks(prod.fields, prod)
        prod_simple.update(simple_types)
        self.cons_attributes = cons_attributes
        self.simple_types = simple_types
        self.prod_simple = prod_simple
        self.field_masks = field_masks
        self.required_masks = required_masks
        self.optional_masks = optional_masks


HEAD = r"""#ifndef LFORTRAN_%(MOD2)s_H
#define LFORTRAN_%(MOD2)s_H

// Generated by grammar/asdl_cpp.py

#include <limits>

#include <libasr/alloc.h>
#include <libasr/location.h>
#include <libasr/colors.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_scopes.h>
#include <libasr/string_utils.h>


namespace LCompilers::%(MOD)s {

enum %(mod)sType
{
    %(types)s
};

struct %(mod)s_t
{
    %(mod)sType type;
    Location loc;
};


template <class T, class U>
inline bool is_a(const U &x)
{
    return T::class_type == x.type;
}

// Cast one level down

template <class T, class U>
static inline T* down_cast(const U *f)
{
    LCOMPILERS_ASSERT(f != nullptr);
    LCOMPILERS_ASSERT(is_a<T>(*f));
    return (T*)f;
}

// Cast two levels down

template <class T>
static inline T* down_cast2(const %(mod)s_t *f)
{
    typedef typename T::parent_type ptype;
    ptype *t = down_cast<ptype>(f);
    return down_cast<T>(t);
}

"""

FOOT = r"""} // namespace LCompilers::%(MOD)s

#endif // LFORTRAN_%(MOD2)s_H
"""

HEAD_VISITOR = r"""#pragma once

// Generated by grammar/asdl_cpp.py

#include <cstring>
#include <limits>
#include <type_traits>
#include <vector>

#include <libasr/alloc.h>
#include <libasr/location.h>
#include <libasr/colors.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_scopes.h>
#include <libasr/string_utils.h>
#include <libasr/asr_base_visitor.h>


namespace LCompilers::ASRUtils {
    // Defined in asr_utils.cpp
    ASR::expr_t* get_designator_base(ASR::expr_t* expr);
    void update_by_reference(ASR::call_arg_t& arg, ASR::expr_t* old_base);
    std::vector<bool> get_by_reference(const ASR::call_arg_t* args, size_t n_args);
    void limit_by_reference(ASR::call_arg_t* args, size_t n_args,
        ASR::symbol_t* procedure, const std::vector<bool>& old);
    void set_by_value(ASR::call_arg_t* args, size_t n_args);
    void set_launch_by_reference(ASR::call_arg_t* args, size_t n_args);
}

namespace LCompilers::%(MOD)s {
"""

HEAD_BASE_VISITOR = r"""#pragma once

// Generated by grammar/asdl_cpp.py

#include <libasr/alloc.h>
#include <libasr/location.h>
#include <libasr/colors.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_scopes.h>
#include <libasr/string_utils.h>


namespace LCompilers::%(MOD)s {
"""

FOOT_VISITOR = r"""}
"""

ast_visitors = [ASTNodeVisitor0, ASTNodeVisitor1, ASTNodeVisitor,
        ASTVisitorVisitor1, ASTVisitorVisitor1b, ASTVisitorVisitor2,
        ASTWalkVisitorVisitor, TreeVisitorVisitor, PickleVisitorVisitor,
        JsonVisitorVisitor, SerializationVisitorVisitor,
        DeserializationVisitorVisitor]

asr_visitors = [ASTNodeVisitor0, ASTNodeVisitor1, ASTNodeVisitor]

asr_base_visitor = [ASTVisitorVisitor1, ASTVisitorVisitor1b, ASTVisitorVisitor2]

asr_visitor_files = [
        ("serialization", SerializationVisitorVisitor),
        ("deserialization", DeserializationVisitorVisitor),
        ("pickle", PickleVisitorVisitor),
        ("text", ASRTextSerializationVisitorVisitor),
        ("text_deserialization", ASRTextDeserializationVisitorVisitor),
        ("symbol", ASRSymbolHelperVisitor),
        ("json", JsonVisitorVisitor),
        ("lookup_name", DefaultLookupNameVisitor),
        ("tree", TreeVisitorVisitor),
        ("pass_walk", ASRPassWalkVisitorVisitor),
        ("expr_stmt_duplicator", ExprStmtDuplicatorVisitor),
        ("expr_base_replacer", ExprBaseReplacerVisitor),
        ("stmt_base_replacer", StmtBaseReplacerVisitor),
        ("expr_call_replacer", CallReplacerOnExpressionsVisitor),
        ("expr_type", ExprTypeVisitor),
        ("expr_value", ExprValueVisitor),
        ("type_intern", TypeInternVisitor),
        ("walk", ASTWalkVisitorVisitor),
    ]


def main(argv):
    if len(argv) == 3:
        def_file, out_file = argv[1:]
    else:
        print("invalid arguments")
        return 2
    mod = asdl.parse(def_file)
    data = ASDLData(mod)
    CollectVisitor(None, data).visit(mod)
    types_ = ", ".join(sums)
    global subs
    subs = {
        "MOD": mod.name.upper(),
        "MOD2": mod.name.upper(),
        "mod": mod.name.lower(),
        "types": types_,
    }
    if subs["MOD"] == "LPYTHON":
        subs["MOD"] = "LPython::AST"
        subs["mod"] = "ast"
        subs["lcompiler"] = "lpython"
    elif subs["MOD"] == "AST":
         subs["MOD"] = "LFortran::AST"
         subs["lcompiler"] = "lfortran"
    elif subs["MOD"] == "LC":
        subs["MOD"] = "LC::AST"
        subs["mod"] = "ast"
        subs["lcompiler"] = "lc"
    else:
        subs["lcompiler"] = "lfortran"
    is_asr = (mod.name.upper() == "ASR")
    generated_files = [Path(out_file)]
    fp = open(out_file, "w", encoding="utf-8")
    try:
        fp.write(HEAD % subs)
        if not is_asr:
            for visitor in ast_visitors:
                visitor(fp, data).visit(mod)
                fp.write("\n\n")
        if is_asr:
            for visitor in asr_visitors:
                visitor(fp, data).visit(mod)
                fp.write("\n\n")
            asr_path = Path(out_file)

            # asr_base_visitor
            filename = "base"
            full_filename = asr_path.with_name(
                    f"{asr_path.stem}_{filename}_visitor{asr_path.suffix}")
            generated_files.append(full_filename)
            with open(full_filename, "w", encoding="utf-8") as f:
                f.write(HEAD_BASE_VISITOR % subs)
                for Visitor in asr_base_visitor:
                    Visitor(f, data).visit(mod)
                    f.write("\n\n")
                f.write(FOOT_VISITOR)

            # asr_visitor_files
            for filename, Visitor in asr_visitor_files:
                full_filename = asr_path.with_name(
                        f"{asr_path.stem}_{filename}_visitor{asr_path.suffix}")
                generated_files.append(full_filename)
                with open(full_filename, "w", encoding="utf-8") as f:
                    f.write(HEAD_VISITOR % subs)
                    Visitor(f, data).visit(mod)
                    f.write("\n\n")
                    f.write(FOOT_VISITOR)
        fp.write(FOOT % subs)
    finally:
        fp.close()


if __name__ == "__main__":
    sys.exit(main(sys.argv))
