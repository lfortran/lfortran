/*
When you modify this file, use:

    ci/generate_lalr1_patch.py

to regenerate the `ci/parser.yy.patch` patch that makes this GLR parser an
LALR(1) parser. The CI enforces this property using `ci/grammar_conflicts.sh`,
see the documentation in that script for details and motivation.
*/

%require "3.0"
%define api.pure
%define api.value.type {LCompilers::LFortran::YYSTYPE}
%param {LCompilers::LFortran::Parser &p}
%locations
%glr-parser
%expect    182 // shift/reduce conflicts
%expect-rr 215 // reduce/reduce conflicts

// Uncomment this to get verbose error messages
//%define parse.error verbose

/*
// Uncomment this to enable parser tracing. Then in the main code, set
// extern int yydebug;
// yydebug=1;
%define parse.trace
%printer { fprintf(yyo, "%s", $$.str().c_str()); } <string>
%printer { fprintf(yyo, "%lld", $$); } <n>
%printer { std::cerr << "AST TYPE: " << $$->type; } <ast>
*/


%code requires // *.h
{
#include <lfortran/parser/parser.h>
}

%code // *.cpp
{

#include <lfortran/parser/parser.h>
#include <lfortran/parser/tokenizer.h>
#include <lfortran/parser/semantics.h>

int yylex(LCompilers::LFortran::YYSTYPE *yylval, YYLTYPE *yyloc,
    LCompilers::LFortran::Parser &p)
{
    if (p.fixed_form) {
        return p.f_tokenizer.lex(p.m_a, *yylval, *yyloc, p.diag, false);
    } else {
        return p.m_tokenizer.lex(p.m_a, *yylval, *yyloc, p.diag, p.continue_compilation);
    }
} // ylex

void yyerror(YYLTYPE *yyloc, LCompilers::LFortran::Parser &p,
    const std::string &msg)
{
    p.handle_yyerror(*yyloc, msg);
}

#define YYLLOC_DEFAULT(Current, Rhs, N)                                 \
    do                                                                  \
      if (N)                                                            \
        {                                                               \
          (Current).first   = YYRHSLOC (Rhs, 1).first;                  \
          (Current).last    = YYRHSLOC (Rhs, N).last;                   \
        }                                                               \
      else                                                              \
        {                                                               \
          (Current).first   = (Current).last   =                        \
            YYRHSLOC (Rhs, 0).last;                                     \
        }                                                               \
    while (0)

// The default YYMAXDEPTH (10000) in Bison is too small for long statements
// whose leading keyword is also a valid identifier (e.g. `allocate(...)`,
// `deallocate(...)`, `if (...)`), where the GLR parser must keep the statement
// and array-assignment parses alive in parallel until the closing `)`.
// YYINITDEPTH stays at 200 and Bison expands on demand, so normal parses incur
// no extra memory cost.
#define YYMAXDEPTH 1000000

} // code


// -----------------------------------------------------------------------------
// List of tokens
// All tokens that we use (including "+" and such) are declared here first
// using the %token line. Each token will end up a member of the "enum
// yytokentype" in parser.tab.hh. Tokens can have a string equivalent (such as
// "+" for TK_PLUS) that is used later in the file to simplify reading it, but
// it is equivalent to TK_PLUS. Bison also allows so called "character token
// type" which are specified using single quotes (and that bypass the %token
// definitions), and those are not used here, and we test that the whole file
// does not contain any single quotes to ensure that.
//
// If this list is updated, update also token2text() in parser.cpp.

// Terminal tokens

%token END_OF_FILE 0
%token TK_NEWLINE
%token <string> TK_NAME
%token <string> TK_DEF_OP
%token <int_suffix> TK_INTEGER
%token <n> TK_LABEL
%token <string> TK_REAL
%token <string> TK_BOZ_CONSTANT
%token <string> TK_HOLLERITH

%token TK_PLUS "+"
%token TK_MINUS "-"
%token TK_STAR "*"
%token TK_SLASH "/"
%token TK_COLON ":"
%token TK_SEMICOLON ";"
%token TK_COMMA ","
%token TK_EQUAL "="
%token TK_LPAREN "("
%token TK_RPAREN ")"
%token TK_LBRACKET "["
%token TK_RBRACKET "]"
%token TK_LBRACE "{"
%token TK_RBRACE "}"
%token TK_RBRACKET_OLD "/)"
%token TK_PERCENT "%"
%token TK_VBAR "|"
%token TK_QUESTION "?"

%token <str_prefix> TK_STRING
%token <string> TK_COMMENT
%token <string> TK_EOLCOMMENT
%token <string> TK_PRAGMA_DECL
%token <string> TK_OMP
%token <string> TK_OMP_END

%token TK_DBL_DOT ".."
%token TK_DBL_COLON "::"
%token TK_POW "**"
%token TK_CONCAT "//"
%token TK_ARROW "=>"
%token TK_COLON_EQUAL ":="

%token TK_EQ "=="
%token TK_NE "/="
%token TK_LT "<"
%token TK_LE "<="
%token TK_GT ">"
%token TK_GE ">="

%token TK_NOT ".not."
%token TK_AND ".and."
%token TK_OR ".or."
%token TK_XOR ".xor."
%token TK_EQV ".eqv."
%token TK_NEQV ".neqv."
%token TK_NIL ".nil."

%token <string> TK_TRUE ".true."
%token <string> TK_FALSE ".false."

%token <string> TK_FORMAT

// Terminal tokens: semi-reserved keywords

%token <string> KW_ABSTRACT
%token <string> KW_ALL
%token <string> KW_ALLOCATABLE
%token <string> KW_ALLOCATE
%token <string> KW_ASSIGN
%token <string> KW_ASSIGNMENT
%token <string> KW_ASSOCIATE
%token <string> KW_ASYNCHRONOUS
%token <string> KW_BACKSPACE
%token <string> KW_BIND
%token <string> KW_BLOCK
%token <string> KW_BYTE
%token <string> KW_CALL
%token <string> KW_CASE
%token <string> KW_CHANGE
%token <string> KW_CHANGE_TEAM
%token <string> KW_CHARACTER
%token <string> KW_CLASS
%token <string> KW_CLOSE
%token <string> KW_CODIMENSION
%token <string> KW_COMMON
%token <string> KW_COMPLEX
%token <string> KW_CONCURRENT
%token <string> KW_CONTAINS
%token <string> KW_CONTIGUOUS
%token <string> KW_CONTINUE
%token <string> KW_CRITICAL
%token <string> KW_CYCLE
%token <string> KW_DATA
%token <string> KW_DEALLOCATE
%token <string> KW_DEFAULT
%token <string> KW_DEFERRED
%token <string> KW_DIMENSION
%token <string> KW_DO
%token <string> KW_DOWHILE
%token <string> KW_DOUBLE
%token <string> KW_DOUBLE_PRECISION
%token <string> KW_DOUBLE_COMPLEX
%token <string> KW_ELEMENTAL
%token <string> KW_ELSE
%token <string> KW_ELSEIF
%token <string> KW_ELSEWHERE

%token <string> KW_END

%token <string> KW_END_PROGRAM
%token <string> KW_ENDPROGRAM

%token <string> KW_END_MODULE
%token <string> KW_ENDMODULE

%token <string> KW_END_SUBMODULE
%token <string> KW_ENDSUBMODULE

%token <string> KW_END_BLOCK
%token <string> KW_ENDBLOCK

%token <string> KW_BLOCKDATA
%token <string> KW_END_BLOCK_DATA
%token <string> KW_ENDBLOCKDATA

%token <string> KW_END_SUBROUTINE
%token <string> KW_ENDSUBROUTINE

%token <string> KW_END_FUNCTION
%token <string> KW_ENDFUNCTION

%token <string> KW_END_PROCEDURE
%token <string> KW_ENDPROCEDURE

%token <string> KW_END_ENUM
%token <string> KW_ENDENUM

%token <string> KW_END_SELECT
%token <string> KW_ENDSELECT

%token <string> KW_END_IF
%token <string> KW_ENDIF

%token <string> KW_END_INTERFACE
%token <string> KW_ENDINTERFACE

%token <string> KW_END_TYPE
%token <string> KW_ENDTYPE

%token <string> KW_END_ASSOCIATE
%token <string> KW_ENDASSOCIATE

%token <string> KW_END_FORALL
%token <string> KW_ENDFORALL

%token <string> KW_END_DO
%token <string> KW_ENDDO

%token <string> KW_END_WHERE
%token <string> KW_ENDWHERE

%token <string> KW_END_CRITICAL
%token <string> KW_ENDCRITICAL

%token <string> KW_END_FILE
%token <string> KW_ENDFILE

%token <string> KW_END_TEAM
%token <string> KW_ENDTEAM

%token <string> KW_ENTRY
%token <string> KW_ENUM
%token <string> KW_ENUMERATOR
%token <string> KW_EQUIVALENCE
%token <string> KW_ERRMSG
%token <string> KW_ERROR
%token <string> KW_EVENT
%token <string> KW_NOTIFY
%token <string> KW_EXIT
%token <string> KW_EXTENDS
%token <string> KW_EXTENSIBLE
%token <string> KW_EXTERNAL
%token <string> KW_FILE
%token <string> KW_FINAL
%token <string> KW_FLUSH
%token <string> KW_FORALL
%token <string> KW_FORMATTED
%token <string> KW_FORM
%token <string> KW_FORM_TEAM
%token <string> KW_FUNCTION
%token <string> KW_GENERIC
%token <string> KW_GO
%token <string> KW_GOTO
%token <string> KW_IF
%token <string> KW_IMAGES
%token <string> KW_IMPLICIT
%token <string> KW_IMPORT
%token <string> KW_IMPURE
%token <string> KW_IN
%token <string> KW_INCLUDE
%token <string> KW_INOUT
%token <string> KW_IN_OUT
%token <string> KW_INQUIRE
%token <string> KW_INSTANTIATE
%token <string> KW_INTEGER
%token <string> KW_INTENT
%token <string> KW_INTERFACE
%token <string> KW_INTRINSIC
%token <string> KW_IS
%token <string> KW_KIND
%token <string> KW_LEN
%token <string> KW_LOCAL
%token <string> KW_LOCAL_INIT
%token <string> KW_LOGICAL
%token <string> KW_MEMORY
%token <string> KW_MODULE
%token <string> KW_MOLD
%token <string> KW_NAME
%token <string> KW_NAMELIST
%token <string> KW_NEW_INDEX
%token <string> KW_NOPASS
%token <string> KW_NON_INTRINSIC
%token <string> KW_NON_OVERRIDABLE
%token <string> KW_NON_RECURSIVE
%token <string> KW_NONE
%token <string> KW_NULLIFY
%token <string> KW_ONLY
%token <string> KW_OPEN
%token <string> KW_OPERATOR
%token <string> KW_OPTIONAL
%token <string> KW_OUT
%token <string> KW_PARAMETER
%token <string> KW_PASS
%token <string> KW_PAUSE
%token <string> KW_POINTER
%token <string> KW_POST
%token <string> KW_PRECISION
%token <string> KW_PRINT
%token <string> KW_PRIVATE
%token <string> KW_PROCEDURE
%token <string> KW_PROGRAM
%token <string> KW_PROTECTED
%token <string> KW_PUBLIC
%token <string> KW_PURE
%token <string> KW_QUIET
%token <string> KW_RANK
%token <string> KW_READ
%token <string> KW_REAL
%token <string> KW_RECURSIVE
%token <string> KW_REDUCE
%token <string> KW_RESULT
%token <string> KW_RETURN
%token <string> KW_REWIND
%token <string> KW_SAVE
%token <string> KW_SELECT
%token <string> KW_SELECT_CASE
%token <string> KW_SELECT_RANK
%token <string> KW_SELECT_TYPE
%token <string> KW_SEQUENCE
%token <string> KW_SHARED
%token <string> KW_SOURCE
%token <string> KW_STAT
%token <string> KW_STOP
%token <string> KW_SUBMODULE
%token <string> KW_SUBROUTINE
%token <string> KW_SYNC
%token <string> KW_SYNC_ALL
%token <string> KW_SYNC_IMAGES
%token <string> KW_SYNC_MEMORY
%token <string> KW_SYNC_TEAM
%token <string> KW_TARGET
%token <string> KW_TEAM
%token <string> KW_TEAM_NUMBER
%token <string> KW_REQUIREMENT
%token <string> KW_REQUIRE
%token <string> KW_TEMPLATE
%token <string> KW_THEN
%token <string> KW_TO
%token <string> KW_TYPE
%token <string> KW_UNFORMATTED
%token <string> KW_USE
%token <string> KW_VALUE
%token <string> KW_VOLATILE
%token <string> KW_WAIT
%token <string> KW_WHERE
%token <string> KW_WHILE
%token <string> KW_WRITE

// LFortran specific
%token <string> KW_LIST
%token <string> KW_SET
%token <string> KW_DICT
%token <string> KW_TUPLE
%token <string> KW_UNION_TYPE
%token <string> KW_END_UNION_TYPE

%type <vec_ast> intrinsic_type_spec_list
%type <ast> union_type_decl
%type <n> enddo
%type <n> end_team_stmt
%type <n> endif
%type <n> end_select_stmt

// Nonterminal tokens

%type <ast> designator
%type <ast> file_unit_expr
%type <ast> read_format_expr
%type <ast> signed_numeric_constant
%type <ast> expr
%type <ast> array_ctor_type_spec
%type <ast> def_unary_operand
%type <ast> cond_expr_tail
%type <ast> cond_consequent
%type <vec_ast> expr_list
%type <vec_ast> expr_list_opt
%type <ast> id
%type <vec_ast> id_list
%type <vec_ast> id_list_opt
%type <ast> script_unit
%type <ast> module
%type <ast> end_module
%type <ast> end_submodule
%type <ast> submodule
%type <ast> block_data
%type <vec_ast> instantiate
%type <ast> interface_decl
%type <ast> interface_stmt
%type <ast> derived_type_decl
%type <vec_ast> deferred_type_decl
%type <ast> deferred_proc_decl
%type <vec_ast> deferred_type_attr_list
%type <ast> deferred_type_attr
%type <ast> deferred_const_decl
%type <ast> deferred_const_attr
%type <vec_ast> deferred_const_attr_list
%type <ast> template_decl
%type <ast> requirement_decl
%type <ast> require_decl
%type <ast> unit_require
%type <vec_ast> instantiate_symbol_list
%type <vec_ast> instantiate_symbol_list_opt
%type <ast> instantiate_symbol
%type <ast> instantiate_arg_spec
%type <ast> enum_decl
%type <ast> program
%type <end_stmt> end_program
%type <ast> id_opt
%type <ast> subroutine
%type <end_stmt> end_subroutine
%type <ast> procedure
%type <end_stmt> end_procedure
%type <ast> sub_or_func
%type <vec_ast> sub_args
%type <vec_ast> id_or_star_list
%type <ast> id_or_star
%type <ast> function
%type <end_stmt> end_function
%type <contains_end> program_contains_end
%type <contains_end> subroutine_contains_end
%type <contains_end> procedure_contains_end
%type <contains_end> function_contains_end
%type <ast> use_statement
%type <ast> use_statement1
%type <ast> use_symbol
%type <vec_ast> use_symbol_list
%type <ast> use_modifier
%type <vec_ast> use_modifiers
%type <vec_ast> use_modifier_list
%type <vec_ast> var_decl_star
%type <vec_var_sym> var_sym_decl_list
%type <ast> var_decl
%type <ast> decl_spec
%type <var_sym> var_sym_decl
%type <vec_dim> array_comp_decl_list
%type <vec_codim> coarray_comp_decl_list
%type <fnarg> fnarray_arg
%type <vec_fnarg> fnarray_arg_list_opt
%type <coarrayarg> coarray_arg
%type <vec_coarrayarg> coarray_arg_list
%type <dim> array_comp_decl
%type <codim> coarray_comp_decl
%type <ast> intrinsic_type_spec
%type <ast> declaration_type_spec
%type <ast> var_type
%type <ast> fn_mod
%type <vec_ast> fn_mod_plus
%type <vec_ast> template_sub_prefix
%type <vec_ast> template_fn_prefix
%type <vec_ast> var_modifiers
%type <vec_ast> enum_var_modifiers
%type <vec_ast> var_modifier_list
%type <ast> var_modifier
%type <stmt_end> statement
%type <stmt_end> statement1
%type <ast> interactive_statement
%type <ast> interactive_statement1
%type <ast> single_line_statement
%type <ast> other_single_line_statement
%type <stmt_end> multi_line_statement
%type <stmt_end> multi_line_statement0
%type <ast> assign_statement
%type <ast> assignment_statement
%type <ast> goto_statement
%type <ast> associate_statement
%type <ast> associate_block
%type <ast> block_statement
%type <ast> subroutine_call
%type <ast> allocate_statement
%type <ast> deallocate_statement
%type <ast> nullify_statement
%type <ast> print_statement
%type <ast> format
%type <ast> open_statement
%type <ast> flush_statement
%type <ast> wait_statement
%type <ast> close_statement
%type <ast> write_statement
%type <ast> read_statement
%type <ast> include_statement
%type <ast> inquire_statement
%type <ast> rewind_statement
%type <ast> backspace_statement
%type <ast> endfile_statement
%type <stmt_end> if_statement
%type <ast> if_statement_single
%type <stmt_end> elseif_block
%type <ast> where_statement
%type <ast> where_statement_single
%type <ast> elsewhere_block
%type <stmt_end> select_statement
%type <stmt_end> select_type_statement
%type <vec_ast> select_type_body_statements
%type <select_body_end> select_type_body_statements_end
%type <ast> select_type_body_statement
%type <stmt_end> select_rank_statement
%type <vec_ast> select_rank_case_stmts
%type <select_body_end> select_rank_case_stmts_end
%type <ast> select_rank_case_stmt
%type <vec_ast> case_statements
%type <select_body_end> case_statements_end
%type <ast> case_statement
%type <vec_ast> case_conditions
%type <ast> case_condition
%type <ast> while_statement
%type <ast> pragma_statement
%type <ast> critical_statement
%type <ast> change_team_statement
%type <vec_ast> coarray_association_list
%type <ast> coarray_association
%type <ast> do_statement
%type <ast> forall_statement
%type <ast> forall_statement_single
%type <vec_ast> concurrent_locality_star
%type <ast> concurrent_locality
%type <reduce_op_type> reduce_op
%type <ast> exit_statement
%type <ast> return_statement
%type <ast> cycle_statement
%type <ast> continue_statement
%type <ast> stop_statement
%type <ast> pause_statement
%type <ast> entry_statement
%type <ast> error_stop_statement
%type <ast> event_post_statement
%type <ast> event_wait_statement
%type <ast> notify_wait_statement
%type <ast> sync_all_statement
%type <ast> sync_images_statement
%type <ast> sync_memory_statement
%type <ast> sync_team_statement
%type <vec_ast> event_wait_spec_list
%type <ast> event_wait_spec
%type <vec_ast> sync_stat_list
%type <vec_ast> event_post_stat_list
%type <ast> sync_stat
%type <ast> format_statement
%type <ast> data_statement
%type <ast> form_team_statement
%type <ast> decl_statement
%type <vec_ast> statements
%type <vec_ast> decl_statements
%type <vec_ast> contains_block
%type <vec_ast> contains_block_opt
%type <vec_ast> sub_or_func_plus
%type <ast> result_opt
%type <ast> result
%type <string> inout
%type <vec_ast> concurrent_control_list
%type <ast> concurrent_control
%type <vec_var_sym> named_constant_def_list
%type <var_sym> named_constant_def
%type <vec_common_block> common_block_list_top
%type <var_sym> common_block_start
%type <var_sym> common_block_object
%type <vec_namelist_group> namelist_group_list
%type <var_sym> namelist_group_start
%type <var_sym> namelist_group_object
%type <vec_ast> data_set_list
%type <ast> data_set
%type <vec_ast> data_object_list
%type <vec_ast> data_stmt_value_list
%type <ast> data_stmt_repeat
%type <ast> data_stmt_constant
%type <ast> data_complex_part
%type <ast> data_object
%type <ast> integer_type_spec
%type <vec_kind_arg> kind_arg_list
%type <kind_arg> kind_arg2
%type <vec_kind_arg> type_param_spec_list
%type <kind_arg> type_param_spec_star
%type <vec_ast> interface_body
%type <ast> interface_item
%type <interface_op_type> operator_type
%type <ast> write_arg
%type <argstarkw> write_arg2
%type <vec_argstarkw> write_arg_list
%type <struct_member> struct_member
%type <vec_struct_member> struct_member_star
%type <ast> bind
%type <ast> bind_opt
%type <ast> import_statement
%type <ast> implicit_statement
%type <ast> implicit_spec
%type <vec_ast> implicit_spec_list
%type <ast> implicit_none_spec
%type <vec_ast> implicit_none_spec_star
%type <ast> procedure_decl
%type <vec_ast> final_procedure_stmt
%type <vec_ast> access_spec_list
%type <ast> access_spec
%type <ast> proc_modifier
%type <vec_ast> procedure_list
%type <vec_ast> derived_type_contains_opt
%type <vec_ast> proc_modifiers
%type <vec_ast> proc_modifier_list
%type <equi> equivalence_set
%type <vec_equi> equivalence_set_list
%type <ast> sep_one
%type <vec_ast> sep

// Precedence

%left TK_DEF_OP
%left ".eqv." ".neqv."
%left ".or." ".xor."
%left ".and."
%precedence ".not."
%left "==" "/=" "<" "<=" ">" ">="
%left "//"
%left "-" "+"
%precedence UMINUS
%left "*" "/"
%right "**"

%start units

%%

// The order of rules does not matter in Bison (unlike in ANTLR). The
// precedence is specified not by the order but by %left and %right directives
// as well as with %dprec.

// ----------------------------------------------------------------------------
// Top level rules to be used for parsing.

// Higher %dprec means higher precedence

units
    : units script_unit  %dprec 9  { RESULT($2); }
    | script_unit        %dprec 10 { RESULT($1); }
    | sep
    ;

script_unit
    : module
    | submodule
    | block_data
    | program
    | subroutine
    | procedure
    | function
    | use_statement
    | implicit_statement
    | var_decl           %dprec 9
    | derived_type_decl
    | union_type_decl
    | enum_decl
    | interface_decl
    | interactive_statement %dprec 7
    // expr sep outranks a statement, so a bare allocate(a) or open(u) would be
    // a call. Each statement below is the statement: allocate, deallocate and
    // nullify act on memory, and open, close, rewind, backspace, endfile,
    // flush, inquire, read and write are I/O. A call in an expression
    // (y = allocate(n)) is still an expression. Do not keep sep on the node: a
    // blank line would become trivia, and the previous AST left that separator
    // off.
    | allocate_statement sep %dprec 9
    | deallocate_statement sep %dprec 9
    | nullify_statement sep %dprec 9
    | open_statement sep %dprec 9
    | close_statement sep %dprec 9
    | rewind_statement sep %dprec 9
    | backspace_statement sep %dprec 9
    | endfile_statement sep %dprec 9
    | flush_statement sep %dprec 9
    | wait_statement sep %dprec 9
    | inquire_statement sep %dprec 9
    | read_statement sep %dprec 9
    | write_statement sep %dprec 9
    | expr sep           %dprec 8
    | KW_END_PROGRAM sep { $$ = SYMBOL($1, @$); }
    | TK_LABEL KW_END sep { $$ = LABELED_END($1, $2, @$); }
    | TK_LABEL KW_END_PROGRAM sep { $$ = LABELED_END($1, $2, @$); }
    | TK_LABEL KW_ENDPROGRAM sep { $$ = LABELED_END($1, $2, @$); }
    ;

// ----------------------------------------------------------------------------
// Module definitions
//
// * private/public blocks
// * interface blocks
//

module
    : KW_MODULE id sep decl_statements contains_block_opt end_module sep {
            LLOC(@$, @6); $$ = MODULE($2, TRIVIA($3, $7, @$), $4, $5, $6, @$); }
    ;

submodule
    : KW_SUBMODULE "(" id ")" id sep decl_statements contains_block_opt
        end_submodule sep {
            LLOC(@$, @9); $$ = SUBMODULE($3, $5, TRIVIA($6, $10, @$), $7, $8, $9, @$); }
    | KW_SUBMODULE "(" id ":" id ")" id sep decl_statements
        contains_block_opt end_submodule sep {
            LLOC(@$, @11); $$ = SUBMODULE1($3, $5, $7, TRIVIA($8, $12, @$), $9, $10, $11, @$); }
    ;

block_data
    : KW_BLOCK KW_DATA sep decl_statements end_blockdata sep {
            $$ = BLOCKDATA(TRIVIA($3, $6, @$), $4, @$); }
    | KW_BLOCK KW_DATA id sep decl_statements end_blockdata sep {
            $$ = BLOCKDATA1($3, TRIVIA($4, $7, @$), $5, @$); }
    | KW_BLOCKDATA sep decl_statements end_blockdata sep {
            $$ = BLOCKDATA(TRIVIA($2, $5, @$), $3, @$); }
    | KW_BLOCKDATA id sep decl_statements end_blockdata sep {
            $$ = BLOCKDATA1($2, TRIVIA($3, $6, @$), $4, @$); }
    ;

interface_decl
    : interface_stmt sep interface_body endinterface sep {
            $$ = INTERFACE($1, TRIVIA($2, $5, @$), $3, @$); }
    ;

interface_stmt
    : KW_INTERFACE { $$ = INTERFACE_HEADER(@$); }
    | KW_INTERFACE id { $$ = INTERFACE_HEADER_NAME($2, @$); }
    | KW_INTERFACE KW_ASSIGNMENT "(" "=" ")" {
        $$ = INTERFACE_HEADER_ASSIGNMENT(@$); }
    | KW_INTERFACE KW_OPERATOR "(" operator_type ")" {
        $$ = INTERFACE_HEADER_OPERATOR($4, @$); }
    | KW_INTERFACE KW_OPERATOR "(" "/)" {
        $$ = INTERFACE_HEADER_OPERATOR(OPERATOR(DIV, @$), @$); }
    | KW_INTERFACE KW_OPERATOR "(" TK_DEF_OP ")" {
        $$ = INTERFACE_HEADER_DEFOP($4, @$); }
    | KW_ABSTRACT KW_INTERFACE { $$ = ABSTRACT_INTERFACE_HEADER(@$); }
    | KW_DEFERRED KW_INTERFACE { $$ = DEFERRED_INTERFACE_HEADER(@$); }
    | KW_INTERFACE KW_WRITE "(" id ")" { $$ = INTERFACE_HEADER_WRITE($4, @$); }
    | KW_INTERFACE KW_READ "(" id ")" { $$ = INTERFACE_HEADER_READ($4, @$); }
    ;

endinterface
    : endinterface0
    | endinterface0 id
    | endinterface0 KW_ASSIGNMENT "(" "=" ")"
    | endinterface0 KW_OPERATOR "(" operator_type ")"
    | endinterface0 KW_OPERATOR "(" "/)"
    | endinterface0 KW_OPERATOR "(" TK_DEF_OP ")"
    | endinterface0 KW_WRITE "(" id ")"
    | endinterface0 KW_READ  "(" id ")"
    ;

endinterface0
    : KW_END_INTERFACE
    | KW_ENDINTERFACE
    ;


interface_body
    : interface_body interface_item { $$ = $1; LIST_ADD($$, $2); }
    | %empty { LIST_NEW($$); }
    ;

interface_item
    : fn_mod_plus KW_PROCEDURE id_list sep {
        $$ = INTERFACE_MODULE_PROC1($1, $3, TRIVIA_AFTER($4, @$), @$); }
    | fn_mod_plus KW_PROCEDURE "::" id_list sep {
        $$ = INTERFACE_MODULE_PROC1($1, $4, TRIVIA_AFTER($5, @$), @$); }
    | KW_PROCEDURE id_list sep {
        $$ = INTERFACE_MODULE_PROC($2, TRIVIA_AFTER($3, @$), @$); }
    | KW_PROCEDURE "::" id_list sep {
        $$ = INTERFACE_MODULE_PROC($3, TRIVIA_AFTER($4, @$), @$); }
    | subroutine {
        $$ = INTERFACE_PROC($1, @$); }
    | function {
        $$ = INTERFACE_PROC($1, @$); }
    ;

enum_decl
    : KW_ENUM enum_var_modifiers sep var_decl_star endenum sep {
        $$ = ENUM($2, TRIVIA($3, $6, @$), $4, @$); }
    ;

endenum
    : KW_END_ENUM
    | KW_ENDENUM
    ;

enum_var_modifiers
    : %empty { LIST_NEW($$); }
    | var_modifier_list { $$ = $1; }
    ;

derived_type_decl
    : KW_TYPE var_modifiers id sep var_decl_star
        derived_type_contains_opt end_type sep {
            $$ = DERIVED_TYPE($2, $3, TRIVIA($4, $8, @$), $5, $6, @$); }
    | KW_TYPE var_modifiers id "(" id_list ")" sep var_decl_star
        derived_type_contains_opt end_type sep {
            $$ = DERIVED_TYPE1($2, $3, $5, TRIVIA($7, $11, @$), $8, $9, @$); }
    ;

deferred_type_decl
    : KW_DEFERRED KW_TYPE "::" id_list sep {
            $$ = DEFERRED_TYPES(p.m_a, nullptr, 0, $4,
                TRIVIA_AFTER($5, @$), @$); }
    | KW_DEFERRED KW_TYPE deferred_type_attr_list "::" id_list sep {
            $$ = DEFERRED_TYPES(p.m_a, $3.p, $3.size(), $5,
                TRIVIA_AFTER($6, @$), @$); }
    ;

deferred_type_attr_list
    : deferred_type_attr_list "," deferred_type_attr { $$ = $1; LIST_ADD($$, $3); }
    | "," deferred_type_attr { LIST_NEW($$); LIST_ADD($$, $2); }
    ;

deferred_type_attr
    : KW_ABSTRACT { $$ = SIMPLE_ATTR(Abstract, @$); }
    | KW_EXTENSIBLE { $$ = SIMPLE_ATTR(Extensible, @$); }
    ;

deferred_const_attr
    : var_modifier { $$ = $1; }
    | KW_RANK "(" expr_list ")" { $$ = ATTR_RANK($3, @$); }
    ;

deferred_const_attr_list
    : deferred_const_attr_list "," deferred_const_attr {
            $$ = $1; LIST_ADD($$, $3); }
    | "," deferred_const_attr { LIST_NEW($$); LIST_ADD($$, $2); }
    ;

deferred_const_decl
    : KW_DEFERRED declaration_type_spec deferred_const_attr_list "::"
      var_sym_decl_list sep {
            LLOC(@$, @5); $$ = DEFERRED_CONST_DECL(p.m_a, $2, $3, $5,
                TRIVIA_AFTER($6, @$), @$); }
    | KW_DEFERRED declaration_type_spec "::" var_sym_decl_list sep {
            LLOC(@$, @4); $$ = DEFERRED_CONST_DECL_NOATTR(p.m_a, $2, $4,
                TRIVIA_AFTER($5, @$), @$); }
    ;

deferred_proc_decl
    : KW_DEFERRED KW_PROCEDURE "(" id ")" "::" id_list sep {
            $$ = DEFERRED_PROCEDURE($4, $7, TRIVIA_AFTER($8, @$),
                SPAN(@1, @7)); }
    | KW_DEFERRED KW_PROCEDURE "(" id ")" id_list sep {
            $$ = DEFERRED_PROCEDURE($4, $6, TRIVIA_AFTER($7, @$),
                SPAN(@1, @6)); }
    ;


union_type_decl
    : KW_UNION_TYPE var_modifiers id sep var_decl_star lf_end_union_type sep {
            $$ = UNION_TYPE($2, $3, TRIVIA($4, $7, @$), $5, @$); }
    ;

template_decl
    : KW_TEMPLATE id "{" id_list_opt "}" sep decl_statements
        contains_block_opt KW_END KW_TEMPLATE id_opt sep {
            $$ = TEMPLATE($2, $4, $7, $8, $11, @$); }
    ;

requirement_decl
    : KW_REQUIREMENT id "{" id_list_opt "}" sep decl_statements
        KW_END KW_REQUIREMENT id_opt sep {
            $$ = REQUIREMENT($2, $4, $7, $10, @$); }
    ;

require_decl
    : KW_REQUIRE "::" unit_require sep {
        $$ = REQUIRE($3, @$); }
    | KW_REQUIRE unit_require sep {
        $$ = REQUIRE($2, @$); }
    ;

unit_require
    : id "{" instantiate_symbol_list_opt "}" { $$ = UNIT_REQUIRE($1, $3, @$); }
    ;

instantiate
    : KW_INSTANTIATE id "{" instantiate_symbol_list_opt "}" sep {
        LIST_NEW($$); LIST_ADD($$, INSTANTIATE1($2, $4, @$)); }
    | KW_INSTANTIATE id "{" instantiate_symbol_list_opt "}" "," KW_ONLY ":" use_symbol_list sep {
        LIST_NEW($$); LIST_ADD($$, INSTANTIATE2($2, $4, $9, @$)); }
    | KW_INSTANTIATE id "{" instantiate_symbol_list_opt "}" "," use_symbol_list sep {
        LIST_NEW($$); LIST_ADD($$, INSTANTIATE2($2, $4, $7, @7));
        LIST_ADD($$, INSTANTIATE1($2, $4, @$)); }
    | KW_INSTANTIATE "::" id "{" instantiate_symbol_list_opt "}" sep {
        LIST_NEW($$); LIST_ADD($$, INSTANTIATE1($3, $5, @$)); }
    | KW_INSTANTIATE "::" id "{" instantiate_symbol_list_opt "}" "," KW_ONLY ":" use_symbol_list sep {
        LIST_NEW($$); LIST_ADD($$, INSTANTIATE2($3, $5, $10, @$)); }
    | KW_INSTANTIATE "::" id "{" instantiate_symbol_list_opt "}" "," use_symbol_list sep {
        LIST_NEW($$); LIST_ADD($$, INSTANTIATE2($3, $5, $8, @8));
        LIST_ADD($$, INSTANTIATE1($3, $5, @$)); }
    | KW_INSTANTIATE "::" id "=>" id "{" instantiate_symbol_list_opt "}" sep {
        LIST_NEW($$); LIST_ADD($$, INSTANTIATE_SUBP($5, $3, $7, @$)); }
    ;

instantiate_symbol_list
    : instantiate_symbol_list "," instantiate_arg_spec { $$ = $1; LIST_ADD($$, $3); }
    | instantiate_arg_spec { LIST_NEW($$); LIST_ADD($$, $1); }

instantiate_symbol_list_opt
    : instantiate_symbol_list
    | %empty { LIST_NEW($$); }

instantiate_arg_spec
    : instantiate_symbol { $$ = $1; }
    | id "=" instantiate_symbol { $$ = ATTR_KEYWORD($1, $3, @$); }

instantiate_symbol
    : var_type %dprec 2 { $$ = $1; }
    | KW_OPERATOR "(" operator_type ")" { $$ = DECL_OP($3, @$); }
    | KW_OPERATOR "(" "/)" { $$ = DECL_OP(OPERATOR(DIV, @$), @$); }
    | KW_OPERATOR "(" TK_DEF_OP ")" { $$ = DECL_DEFOP($3, @$); }
    | expr %dprec 1 { $$ = instantiate_arg_expr(p.m_a, $1, @$); }

end_type
    : KW_END_TYPE id_opt
    | KW_ENDTYPE id_opt
    ;

lf_end_union_type
    : KW_END_UNION_TYPE id_opt
    ;

derived_type_contains_opt
    : KW_CONTAINS sep procedure_list { $$ = $3; }
    | KW_CONTAINS sep { LIST_NEW($$); }
    | %empty { LIST_NEW($$); }
    ;

procedure_list
    : procedure_list procedure_decl { $$ = $1; LIST_ADD($$, $2); }
    | procedure_list final_procedure_stmt { $$ = LIST_EXTEND(p.m_a, $1, $2); }
    | procedure_decl { LIST_NEW($$); LIST_ADD($$, $1); }
    | final_procedure_stmt { $$ = $1; }
    ;

final_procedure_stmt
    : KW_FINAL "::" id_list sep {
        $$ = FINAL_SUBROUTINE_NAMES($3, TRIVIA_AFTER($4, @$), @$); }
    | KW_FINAL id_list sep {
        $$ = FINAL_SUBROUTINE_NAMES($2, TRIVIA_AFTER($3, @$), @$); }
    ;

procedure_decl
    : KW_PROCEDURE proc_modifiers use_symbol_list sep {
            $$ = DERIVED_TYPE_PROC($2, $3, TRIVIA_AFTER($4, @$), @$); }
    | KW_PROCEDURE "(" id ")" proc_modifiers use_symbol_list sep {
            $$ = DERIVED_TYPE_PROC1($3, $5, $6, TRIVIA_AFTER($7, @$), @$); }
    | KW_GENERIC access_spec_list KW_OPERATOR "(" operator_type ")" "=>" id_list sep {
            $$ = GENERIC_OPERATOR($2, $5, $8, TRIVIA_AFTER($9, @$), @$); }
    | KW_GENERIC access_spec_list KW_OPERATOR "(" "/)" "=>" id_list sep {
            $$ = GENERIC_OPERATOR($2, OPERATOR(DIV, @$), $7, TRIVIA_AFTER($8, @$), @$); }
    | KW_GENERIC access_spec_list KW_OPERATOR "(" TK_DEF_OP ")" "=>" id_list sep {
            $$ = GENERIC_DEFOP($2, $5, $8, TRIVIA_AFTER($9, @$), @$); }
    | KW_GENERIC access_spec_list KW_ASSIGNMENT "(" "=" ")" "=>" id_list sep {
            $$ = GENERIC_ASSIGNMENT($2, $8, TRIVIA_AFTER($9, @$), @$); }
    | KW_GENERIC access_spec_list id "=>" id_list sep {
            $$ = GENERIC_NAME($2, $3, $5, TRIVIA_AFTER($6, @$), @$); }
    | KW_GENERIC access_spec_list KW_WRITE "(" id ")" "=>" id_list sep {
            $$ = GENERIC_WRITE($2, $5, $8, TRIVIA_AFTER($9, @$), @$); }
    | KW_GENERIC access_spec_list KW_READ "(" id ")" "=>" id_list sep {
            $$ = GENERIC_READ($2, $5, $8, TRIVIA_AFTER($9, @$), @$); }
    | KW_PRIVATE sep { $$ = PRIVATE(Private, TRIVIA_AFTER($2, @$), @$); }
    ;

access_spec_list
    : "::" { LIST_NEW($$); }
    | access_spec "::" { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

access_spec
    : "," KW_PRIVATE  { $$ = SIMPLE_ATTR(Private, @$); }
    | "," KW_PUBLIC { $$ = SIMPLE_ATTR(Public, @$); }
    ;

operator_type
    : "+"      { $$ = OPERATOR(PLUS, @$); }
    | "-"      { $$ = OPERATOR(MINUS, @$); }
    | "*"      { $$ = OPERATOR(STAR, @$); }
    | "/"      { $$ = OPERATOR(DIV, @$); }
    | "**"     { $$ = OPERATOR(POW, @$); }
    | "=="     { $$ = OPERATOR(EQ, @$); }
    | "/="     { $$ = OPERATOR(NOTEQ, @$); }
    | ">"      { $$ = OPERATOR(GT, @$); }
    | ">="     { $$ = OPERATOR(GTE, @$); }
    | "<"      { $$ = OPERATOR(LT, @$); }
    | "<="     { $$ = OPERATOR(LTE, @$); }
    | "//"     { $$ = OPERATOR(CONCAT, @$); }
    | ".not."  { $$ = OPERATOR(NOT, @$); }
    | ".and."  { $$ = OPERATOR(AND, @$); }
    | ".or."   { $$ = OPERATOR(OR, @$); }
    | ".xor."  { $$ = OPERATOR(XOR, @$); }
    | ".eqv."  { $$ = OPERATOR(EQV, @$); }
    | ".neqv." { $$ = OPERATOR(NEQV, @$); }
    ;

proc_modifiers
    : %empty { LIST_NEW($$); }
    | "::" { LIST_NEW($$); }
    | proc_modifier_list "::" { $$ = $1; }
    ;

proc_modifier_list
    : proc_modifier_list "," proc_modifier { $$ = $1; LIST_ADD($$, $3); }
    | "," proc_modifier { LIST_NEW($$); LIST_ADD($$, $2); }
    ;

proc_modifier
    : KW_PRIVATE  { $$ = SIMPLE_ATTR(Private, @$); }
    | KW_PUBLIC { $$ = SIMPLE_ATTR(Public, @$); }
    | KW_PASS { $$ = PASS(nullptr, @$); }
    | KW_PASS "(" id ")" { $$ = PASS($3, @$); }
    | KW_NOPASS { $$ = SIMPLE_ATTR(NoPass, @$); }
    | KW_DEFERRED { $$ = SIMPLE_ATTR(Deferred, @$); }
    | KW_NON_OVERRIDABLE { $$ = SIMPLE_ATTR(NonDeferred, @$); }
    ;


// ----------------------------------------------------------------------------
// Subroutine/Procedure/functions/program definitions


program
    : KW_PROGRAM id sep decl_statements program_contains_end sep {
      LLOC(@$, @5); $$ = PROGRAM($2, TRIVIA($3, $6, @$), $4, $5, @$); }
    ;

program_contains_end
    : end_program { $$ = CONTAINS_END1(p.m_a, $1); }
    | contains_block end_program { $$ = CONTAINS_END2(p.m_a, $1, $2); }
    ;

end_program
    : KW_END_PROGRAM id_opt { $$ = END_STMT($2, 0, @$); }
    | KW_ENDPROGRAM id_opt { $$ = END_STMT($2, 0, @$); }
    | KW_END { $$ = END_STMT(nullptr, 0, @$); }
    | TK_LABEL KW_END_PROGRAM id_opt { $$ = END_STMT($3, $1, @$); }
    | TK_LABEL KW_ENDPROGRAM id_opt { $$ = END_STMT($3, $1, @$); }
    | TK_LABEL KW_END { $$ = END_STMT(nullptr, $1, @$); }
    ;

end_module
    : KW_END_MODULE id_opt { $$ = $2; }
    | KW_ENDMODULE id_opt { $$ = $2; }
    | KW_END { $$ = nullptr; }
    ;

end_submodule
    : KW_END_SUBMODULE id_opt { $$ = $2; }
    | KW_ENDSUBMODULE id_opt { $$ = $2; }
    | KW_END { $$ = nullptr; }
    ;

end_blockdata
    : KW_END_BLOCK_DATA id_opt
    | KW_ENDBLOCKDATA id_opt
    | KW_END
    ;

end_subroutine
    : KW_END_SUBROUTINE id_opt { $$ = END_STMT($2, 0, @$); }
    | KW_ENDSUBROUTINE id_opt { $$ = END_STMT($2, 0, @$); }
    | KW_END { $$ = END_STMT(nullptr, 0, @$); }
    | TK_LABEL KW_END_SUBROUTINE id_opt { $$ = END_STMT($3, $1, @$); }
    | TK_LABEL KW_ENDSUBROUTINE id_opt { $$ = END_STMT($3, $1, @$); }
    | TK_LABEL KW_END { $$ = END_STMT(nullptr, $1, @$); }
    ;

end_procedure
    : KW_END_PROCEDURE id_opt { $$ = END_STMT($2, 0, @$); }
    | KW_ENDPROCEDURE id_opt { $$ = END_STMT($2, 0, @$); }
    | KW_END { $$ = END_STMT(nullptr, 0, @$); }
    | TK_LABEL KW_END_PROCEDURE id_opt { $$ = END_STMT($3, $1, @$); }
    | TK_LABEL KW_ENDPROCEDURE id_opt { $$ = END_STMT($3, $1, @$); }
    | TK_LABEL KW_END { $$ = END_STMT(nullptr, $1, @$); }
    ;

end_function
    : KW_END_FUNCTION id_opt { $$ = END_STMT($2, 0, @$); }
    | KW_ENDFUNCTION id_opt { $$ = END_STMT($2, 0, @$); }
    | KW_END { $$ = END_STMT(nullptr, 0, @$); }
    | TK_LABEL KW_END_FUNCTION id_opt { $$ = END_STMT($3, $1, @$); }
    | TK_LABEL KW_ENDFUNCTION id_opt { $$ = END_STMT($3, $1, @$); }
    | TK_LABEL KW_END { $$ = END_STMT(nullptr, $1, @$); }
    ;

end_associate
    : KW_END_ASSOCIATE
    | KW_ENDASSOCIATE
    ;

end_block
    : KW_END_BLOCK
    | KW_ENDBLOCK
    ;

end_select
    : KW_END_SELECT
    | KW_ENDSELECT
    ;

end_critical
    : KW_END_CRITICAL
    | KW_ENDCRITICAL
    ;

end_team
    : KW_END_TEAM
    | KW_ENDTEAM
    ;

subroutine
    : KW_SUBROUTINE id sub_args bind_opt sep decl_statements
        subroutine_contains_end sep {
            LLOC(@$, @7); $$ = SUBROUTINE($2, $3, $4, TRIVIA($5, $8, @$),
                $6, $7, @$); }
    | fn_mod_plus KW_SUBROUTINE id sub_args bind_opt sep decl_statements
        subroutine_contains_end sep {
            LLOC(@$, @8); $$ = SUBROUTINE1($1, $3, $4, $5, TRIVIA($6, $9, @$),
                $7, $8, @$); }
    | template_sub_prefix id "{" id_list "}" sub_args bind_opt
    sep decl_statements end_subroutine sep {
            LLOC(@$, @10); $$ = TEMPLATED_SUBROUTINE1($1, $2, $4, $6, $7,
                TRIVIA($8, $11, @$), $9, $10, @$); }
    ;

template_sub_prefix
    : KW_TEMPLATE KW_SUBROUTINE { LIST_NEW($$); }
    | KW_TEMPLATE fn_mod_plus KW_SUBROUTINE { $$ = $2; }
    | fn_mod_plus KW_TEMPLATE KW_SUBROUTINE { $$ = $1; }
    | fn_mod_plus KW_TEMPLATE fn_mod_plus KW_SUBROUTINE {
            $$ = concat_prefix(p.m_a, $1, $3); }
    ;

subroutine_contains_end
    : end_subroutine { $$ = CONTAINS_END1(p.m_a, $1); }
    | contains_block end_subroutine {
            $$ = CONTAINS_END2(p.m_a, $1, $2); }
    ;

procedure
    : fn_mod_plus KW_PROCEDURE id sub_args sep decl_statements
        procedure_contains_end sep {
            LLOC(@$, @8); $$ = PROCEDURE($1, $3, $4, TRIVIA($5, $8, @$),
                $6, $7, @$); }
    ;

procedure_contains_end
    : end_procedure { $$ = CONTAINS_END1(p.m_a, $1); }
    | contains_block end_procedure {
            $$ = CONTAINS_END2(p.m_a, $1, $2); }
    ;

function
    : KW_FUNCTION id "(" id_list_opt ")"
        sep decl_statements function_contains_end sep {
            LLOC(@$, @8); $$ = FUNCTION0($2, $4, nullptr, nullptr,
                TRIVIA($6, $9, @$), $7, $8, @$); }
    | KW_FUNCTION id "(" id_list_opt ")"
        bind
        result_opt
        sep decl_statements function_contains_end sep {
            LLOC(@$, @10); $$ = FUNCTION0($2, $4, $7, $6, TRIVIA($8, $11, @$),
                $9, $10, @$); }
    | KW_FUNCTION id "(" id_list_opt ")"
        result
        bind_opt
        sep decl_statements function_contains_end sep {
            LLOC(@$, @10); $$ = FUNCTION0($2, $4, $6, $7, TRIVIA($8, $11, @$),
                $9, $10, @$); }
    | fn_mod_plus KW_FUNCTION id "(" id_list_opt ")"
        sep decl_statements function_contains_end sep {
            LLOC(@$, @9); $$ = FUNCTION($1, $3, $5, nullptr, nullptr,
                TRIVIA($7, $10, @$), $8, $9, @$); }
    | fn_mod_plus KW_FUNCTION id "(" id_list_opt ")"
        bind
        result_opt
        sep decl_statements function_contains_end sep {
            LLOC(@$, @11); $$ = FUNCTION($1, $3, $5, $8, $7,
                TRIVIA($9, $12, @$), $10, $11, @$); }
    | fn_mod_plus KW_FUNCTION id "(" id_list_opt ")"
        result
        bind_opt
        sep decl_statements function_contains_end sep {
            LLOC(@$, @11); $$ = FUNCTION($1, $3, $5, $7, $8,
                TRIVIA($9, $12, @$), $10, $11, @$); }
    | template_fn_prefix id "{" id_list "}" "(" id_list_opt ")"
        result_opt
        bind_opt
        sep decl_statements
        end_function sep {
            LLOC(@$, @13); $$ = TEMPLATED_FUNCTION($1, $2, $4, $7, $9, $10,
                TRIVIA($11, $14, @$), $12, $13, @$); }
    ;

template_fn_prefix
    : KW_TEMPLATE KW_FUNCTION { LIST_NEW($$); }
    | KW_TEMPLATE fn_mod_plus KW_FUNCTION { $$ = $2; }
    | fn_mod_plus KW_TEMPLATE KW_FUNCTION { $$ = $1; }
    | fn_mod_plus KW_TEMPLATE fn_mod_plus KW_FUNCTION {
            $$ = concat_prefix(p.m_a, $1, $3); }
    ;

function_contains_end
    : end_function { $$ = CONTAINS_END1(p.m_a, $1); }
    | contains_block end_function {
            $$ = CONTAINS_END2(p.m_a, $1, $2); }
    ;

fn_mod_plus
    : fn_mod_plus fn_mod { $$ = $1; LIST_ADD($$, $2); }
    | fn_mod { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

fn_mod
    : var_type { $$ = $1; }
    | KW_ELEMENTAL { $$ = SIMPLE_ATTR(Elemental, @$); }
    | KW_IMPURE { $$ = SIMPLE_ATTR(Impure, @$); }
    | KW_MODULE { $$ = SIMPLE_ATTR(Module, @$); }
    | KW_PURE { $$ = SIMPLE_ATTR(Pure, @$); }
    | KW_RECURSIVE {  $$ = SIMPLE_ATTR(Recursive, @$); }
    | KW_NON_RECURSIVE {  $$ = SIMPLE_ATTR(NonRecursive, @$); }
    ;

contains_block_opt
    : contains_block
    | %empty { LIST_NEW($$); }
    ;

contains_block
    : KW_CONTAINS sep sub_or_func_plus { $$ = $3; }
    | KW_CONTAINS sep { LIST_NEW($$); }
    ;

sub_or_func_plus
    : sub_or_func_plus sub_or_func { LIST_ADD($$, $2); }
    | sub_or_func { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

sub_or_func
    : subroutine
    | function
    | procedure
    ;

sub_args
    : "(" id_or_star_list ")" { $$ = $2; }
    | %empty { LIST_NEW($$); }
    ;

id_or_star_list
    : id_or_star_list "," id_or_star { $$ = $1; LIST_ADD($$, $3); }
    | id_or_star { LIST_NEW($$); LIST_ADD($$, $1); }
    | %empty { LIST_NEW($$); }
    ;

id_or_star
    : id  { $$ = $1; }
    | "*" { $$ = nullptr; }
    ;

bind_opt
    : bind { $$ = $1; }
    | %empty { $$ = nullptr; }
    ;

bind
    : KW_BIND "(" write_arg_list ")" { $$ = BIND2($3, @$); }
    ;

result_opt
    : result { $$ = $1; }
    | %empty { $$ = nullptr; }
    ;

result
    : KW_RESULT "(" id ")" { $$ = $3; }
    ;

implicit_statement
    : KW_IMPLICIT KW_NONE sep { $$ = IMPLICIT_NONE(TRIVIA_AFTER($3, @$), @$); }
    | KW_IMPLICIT KW_NONE "(" implicit_none_spec_star ")" sep {
            $$ = IMPLICIT_NONE2($4, TRIVIA_AFTER($6, @$), @$); }
    | KW_IMPLICIT implicit_spec_list sep {
            $$ = IMPLICIT($2, TRIVIA_AFTER($3, @$), @$); }
    ;

implicit_spec_list
    : implicit_spec_list "," implicit_spec { $$ = $1; LIST_ADD($$, $3); }
    | implicit_spec { LIST_NEW($$); LIST_ADD($$, $1); }
    ;


implicit_spec
    : KW_INTEGER "(" kind_arg_list ")" "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_KIND(Integer, $3, @$), $6, @$); }
    | KW_INTEGER "*" TK_INTEGER "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_INT(Integer, $3, @$), $5, @$);
	    WARN_INTEGERSTAR($3, @2);}
    | KW_INTEGER "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE(Integer, @$), $3, @$); }

    | KW_CHARACTER "(" kind_arg_list ")" "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_KIND(Character, $3, @$), $6, @$); }
    | KW_CHARACTER "*" TK_INTEGER "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_INT(Character, $3, @$), $5, @$);
	    WARN_CHARACTERSTAR($3, @2);}
    | KW_CHARACTER "*" "(" expr ")" "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_EXPR(Character, $4, @$), $7, @$);
	    WARN_CHARACTERSTAR_EXPR(@2);}
    | KW_CHARACTER "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE(Character, @$), $3, @$); }

    | KW_REAL "(" kind_arg_list ")" "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_KIND(Real, $3, @$), $6, @$); }
    | KW_REAL "*" TK_INTEGER "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_INT(Real, $3, @$), $5, @$);
	    WARN_REALSTAR($3, @2); }
    | KW_REAL "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE(Real, @$), $3, @$); }

    | KW_LOGICAL "(" kind_arg_list ")" "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_KIND(Logical, $3, @$), $6, @$); }
    | KW_LOGICAL "*" TK_INTEGER "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_INT(Logical, $3, @$), $5, @$);
	    WARN_LOGICALSTAR($3, @2);}
    | KW_LOGICAL "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE(Logical, @$), $3, @$); }

    | KW_COMPLEX "(" kind_arg_list ")" "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_KIND(Complex, $3, @$), $6, @$); }
    | KW_COMPLEX "*" TK_INTEGER "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_INT(Complex, DIV2($3), @$), $5, @$);
	    WARN_COMPLEXSTAR($3, @2);}
    | KW_COMPLEX "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE(Complex, @$), $3, @$); }

    | KW_DOUBLE KW_PRECISION "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE(DoublePrecision, @$), $4, @$); }
    | KW_DOUBLE_PRECISION "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE(DoublePrecision, @$), $3, @$); }
    | KW_DOUBLE KW_COMPLEX "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE(DoubleComplex, @$), $4, @$); }
    | KW_DOUBLE_COMPLEX "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE(DoubleComplex, @$), $3, @$); }

    | KW_TYPE "(" intrinsic_type_spec ")" "(" kind_arg_list ")"  %dprec 2 {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_ATTR(Type, $3, @$), $6, @$); }
    | KW_TYPE "(" id ")" "(" kind_arg_list ")" %dprec 1 {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_NAME(Type, $3, @$), $6, @$);}
    | KW_CLASS "(" id ")"  "(" kind_arg_list ")" {
            $$ = IMPLICIT_SPEC(ATTR_TYPE_NAME(Class, $3, @$), $6, @$); }
    ;

implicit_none_spec_star
    : implicit_none_spec_star "," implicit_none_spec { $$ = $1; LIST_ADD($$, $3); }
    | implicit_none_spec { LIST_NEW($$); LIST_ADD($$, $1); }
    | %empty { LIST_NEW($$); }
    ;

implicit_none_spec
    : KW_EXTERNAL { $$ = IMPLICIT_NONE_EXTERNAL(@$); }
    | KW_TYPE { $$ = IMPLICIT_NONE_TYPE(@$); }
    ;

use_statement
    : use_statement1 sep { $$ = $1; TRIVIA2_($$, TRIVIA_AFTER($2, @$)); }
    ;

use_statement1
    : KW_USE use_modifiers id { $$ = USE1($2, $3, nullptr, @$); }
    | KW_USE use_modifiers id "," KW_ONLY ":" use_symbol_list {
            $$ = USE2($2, $3, $7, nullptr, @$); }
    | KW_USE use_modifiers id "," KW_ONLY ":" {
            $$ = USE3($2, $3, nullptr, @$); }
    | KW_USE use_modifiers id "," use_symbol_list {
            $$ = USE4($2, $3, $5, nullptr, @$); }
    ;

import_statement
    : KW_IMPORT sep { $$ = IMPORT0(Default, TRIVIA_AFTER($2, @$), @$); }
    | KW_IMPORT id_list sep { $$ = IMPORT1($2, Default, TRIVIA_AFTER($3, @$), @$); }
    | KW_IMPORT "::" id_list sep { $$ = IMPORT1($3, Default, TRIVIA_AFTER($4, @$), @$); }
    | KW_IMPORT "," KW_ONLY ":" id_list sep { $$ = IMPORT1($5, Only, TRIVIA_AFTER($6, @$), @$); }
    | KW_IMPORT "," KW_NONE sep { $$ = IMPORT0(None, TRIVIA_AFTER($4, @$), @$); }
    | KW_IMPORT "," KW_ALL sep { $$ = IMPORT0(All, TRIVIA_AFTER($4, @$), @$); }
    ;

use_symbol_list
    : use_symbol_list "," use_symbol { $$ = $1; LIST_ADD($$, $3); }
    | use_symbol { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

use_symbol
    : id          { $$ = USE_SYMBOL1($1, @$); }
    | id "=>" id  { $$ = USE_SYMBOL2($1, $3, @$); }
    | KW_ASSIGNMENT "(" "=" ")"  { $$ = USE_ASSIGNMENT(@$); }
    | KW_OPERATOR "(" operator_type ")"  { $$ = INTRINSIC_OPERATOR($3, @$); }
    | KW_OPERATOR "(" "/)"  { $$ = INTRINSIC_OPERATOR(OPERATOR(DIV, @$), @$); }
    | KW_OPERATOR "(" TK_DEF_OP ")"  { $$ = DEFINED_OPERATOR($3, @$); }
    | KW_OPERATOR "(" TK_DEF_OP ")" "=>" KW_OPERATOR "(" TK_DEF_OP ")" {
        $$ = RENAME_OPERATOR($3, $8, @$); }
    | KW_WRITE "(" id ")" { $$ = USE_WRITE($3, @$); }
    | KW_READ "(" id ")" { $$ = USE_READ($3, @$); }
    ;

use_modifiers
    : %empty { LIST_NEW($$); }
    | "::" { LIST_NEW($$); }
    | use_modifier_list "::" { $$ = $1; }
    ;

use_modifier_list
    : use_modifier_list "," use_modifier { $$=$1; LIST_ADD($$, $3); }
    | "," use_modifier { LIST_NEW($$); LIST_ADD($$, $2); }
    ;

use_modifier
    : KW_INTRINSIC { $$ = SIMPLE_ATTR(Intrinsic, @$); }
    | KW_NON_INTRINSIC { $$ = SIMPLE_ATTR(Non_Intrinsic, @$); }
    ;

var_decl_star
    : var_decl_star var_decl { $$ = $1; LIST_ADD($$, $2); }
    | %empty { LIST_NEW($$); }
    ;

var_decl
    : TK_LABEL var_type var_modifier_list "::" var_sym_decl_list sep {
        LLOC(@$, @5); $$ = VAR_DECL1a($2, $3, $5, TRIVIA_AFTER($6, @$), @$); }
    | TK_LABEL var_type "::" var_sym_decl_list sep {
        LLOC(@$, @4); $$ = VAR_DECL1b($2, $4, TRIVIA_AFTER($5, @$), @$); }
    | TK_LABEL var_type var_sym_decl_list sep {
        LLOC(@$, @3); $$ = VAR_DECL1c($2, $3, TRIVIA_AFTER($4, @$), @$); }
    | TK_LABEL var_type "," var_sym_decl_list sep {
        LLOC(@$, @4); $$ = fn_VAR_DECL1d(p.m_a, $2, $4, TRIVIA_AFTER($5, @$), @$, p.diag); }
    | var_type var_modifier_list "::" var_sym_decl_list sep {
        LLOC(@$, @4); $$ = VAR_DECL1a($1, $2, $4, TRIVIA_AFTER($5, @$), @$); }
    | var_type "::" var_sym_decl_list sep {
        LLOC(@$, @3); $$ = VAR_DECL1b($1, $3, TRIVIA_AFTER($4, @$), @$); }
    | var_type var_sym_decl_list sep {
        LLOC(@$, @2); $$ = VAR_DECL1c($1, $2, TRIVIA_AFTER($3, @$), @$); }
    | var_type "," var_sym_decl_list sep {
        LLOC(@$, @3); $$ = fn_VAR_DECL1d(p.m_a, $1, $3, TRIVIA_AFTER($4, @$), @$, p.diag); }
    | var_modifier sep {
        LLOC(@$, @1); $$ = VAR_DECL2($1, TRIVIA_AFTER($2, @$), @$); }
    | var_modifier var_sym_decl_list sep {
        LLOC(@$, @2); $$ = VAR_DECL3($1, $2, TRIVIA_AFTER($3, @$), @$); }
    | var_modifier "::" var_sym_decl_list sep {
        LLOC(@$, @3); $$ = VAR_DECL3($1, $3, TRIVIA_AFTER($4, @$), @$); }
    | KW_PARAMETER "(" named_constant_def_list ")" sep {
        LLOC(@$, @4); $$ = VAR_DECL_PARAMETER($3, TRIVIA_AFTER($5, @$), @$); }
    | KW_NAMELIST namelist_group_list sep {
        LLOC(@$, @2); $$ = VAR_DECL_NAMELIST($2, TRIVIA_AFTER($3, @$), @$);}
    | KW_COMMON common_block_list_top sep {
        LLOC(@$, @2); $$ = VAR_DECL_COMMON($2, TRIVIA_AFTER($3, @$), @$); }
    | KW_EQUIVALENCE equivalence_set_list sep {
        LLOC(@$, @2); $$ = VAR_DECL_EQUIVALENCE($2, TRIVIA_AFTER($3, @$), @$);}
    | TK_PRAGMA_DECL sep {
        LLOC(@$, @1); $$ = VAR_DECL_PRAGMA($1, TRIVIA_AFTER($2, @$), @$);}
    ;

equivalence_set_list
    : equivalence_set_list "," equivalence_set { $$ = $1; PLIST_ADD($$, $3); }
    | equivalence_set { LIST_NEW($$); PLIST_ADD($$, $1); }
    ;

equivalence_set
    : "(" expr_list ")" { $$ = EQUIVALENCE_SET($2, @$); }
    ;

named_constant_def_list
    : named_constant_def_list "," named_constant_def {
            $$ = $1; PLIST_ADD($$, $3); }
    | named_constant_def { LIST_NEW($$); PLIST_ADD($$, $1); }
    ;

named_constant_def
    : id "=" expr { $$ = VAR_SYM_DIM_INIT($1, nullptr, 0, $3, Equal, @$); }
    ;

namelist_group_list
    : namelist_group_start namelist_group_object {
        NAMELIST_GROUP_1($$, $1, $2); }
    | namelist_group_list "," namelist_group_object {
        NAMELIST_GROUP_2($$, $1, $3); }
    | namelist_group_list namelist_group_start namelist_group_object {
        NAMELIST_GROUP_3($$, $1, $2, $3); }
    | namelist_group_list "," namelist_group_start namelist_group_object {
        NAMELIST_GROUP_3($$, $1, $3, $4); }
    ;

namelist_group_start
    : "/" id "/" { $$ = VAR_SYM_NAME($2, None, @$); }
    ;

namelist_group_object
    : id { $$ = VAR_SYM_NAME($1, None, @$); }
    ;

common_block_list_top
    : common_block_object {
        COMMON_BLOCK_1($$, $1, @$) }
    | common_block_start common_block_object {
        COMMON_BLOCK_2($$, $1, $2, @$) }
    | common_block_list_top "," common_block_object {
        COMMON_BLOCK_3($$, $1, $3, @$) }
    | common_block_list_top common_block_start common_block_object {
        COMMON_BLOCK_5($$, $1, $2, $3, @$) }
    | common_block_list_top "," common_block_start common_block_object {
        COMMON_BLOCK_5($$, $1, $3, $4, @$) }
    ;

common_block_start
    : "/" id "/" { $$ = VAR_SYM_NAME($2, None, @$); }
    | "/" "/" { $$ = VAR_SYM_EMPTY(@$); }
    | "//" { $$ = VAR_SYM_EMPTY(@$); }
    ;

common_block_object
    : id { $$ = VAR_SYM_NAME($1, None, @$); }
    | id "(" array_comp_decl_list ")" { $$ = VAR_SYM_DIM($1, $3.p, $3.n, None, @$); }
    ;

data_set_list
    : data_set_list "," data_set { $$ = $1; LIST_ADD($$, $3); }
    | data_set_list data_set { $$ = $1; LIST_ADD($$, $2); }
    | data_set { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

data_set
    : data_object_list "/" data_stmt_value_list "/" { $$ = DATA($1, $3, @$); }
    ;

data_object_list
    : data_object_list "," data_object { $$ = $1; LIST_ADD($$, $3); }
    | data_object { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

data_object
    : id { $$ = $1; }
    | struct_member_star id { NAME1($$, $2, $1, @$); }
    | id "(" fnarray_arg_list_opt ")" { $$ = FUNCCALLORARRAY($1, $3, @$); }
    | struct_member_star id "(" fnarray_arg_list_opt ")" {
        $$ = FUNCCALLORARRAY2($1, $2, $4, @$); }
    | "(" data_object_list "," id "=" expr "," expr ")" {
            $$ = DATA_IMPLIED_DO1($2, nullptr, $4, $6, $8, @$); }
    | "(" data_object_list "," integer_type_spec "::" id "=" expr "," expr ")" {
            $$ = DATA_IMPLIED_DO1($2, $4, $6, $8, $10, @$); }
    | "(" data_object_list "," id "=" expr "," expr "," expr ")" {
            $$ = DATA_IMPLIED_DO2($2, nullptr, $4, $6, $8, $10, @$); }
    | "(" data_object_list "," integer_type_spec "::" id "=" expr "," expr "," expr ")" {
            $$ = DATA_IMPLIED_DO2($2, $4, $6, $8, $10, $12, @$); }
    ;

data_stmt_value_list
    : data_stmt_value_list "," data_stmt_constant { $$ = $1; LIST_ADD($$, $3); }
    | data_stmt_value_list "," data_stmt_repeat "*" data_stmt_constant {
            $$ = $1; REPEAT_LIST_ADD($$, $3, $5); }
    | data_stmt_constant { LIST_NEW($$); LIST_ADD($$, $1); }
    | data_stmt_repeat "*" data_stmt_constant { LIST_NEW($$); REPEAT_LIST_ADD($$, $1, $3); }
    ;

data_stmt_repeat
    : designator { $$ = $1; }
    | TK_INTEGER { $$ = INTEGER($1, @$); }
    ;


signed_numeric_constant
    : TK_INTEGER { $$ = INTEGER($1, @$); }
    | TK_REAL { $$ = REAL($1, @$); }
    | "-" signed_numeric_constant %prec UMINUS { $$ = UNARY_MINUS($2, @$); }
    | "+" signed_numeric_constant %prec UMINUS { $$ = UNARY_PLUS ($2, @$); }
    ;

// F2023 R719/R720: real-part and imag-part are a signed numeric literal or a
// named constant (a name), not a general expression. A sign on a name, as in
// (-a, 0.0), is not a complex literal.
data_complex_part
    : signed_numeric_constant { $$ = $1; }
    | id { $$ = $1; }
    ;

data_stmt_constant
    : designator { $$ = $1; }
    | signed_numeric_constant { $$ = $1; }
    | TK_STRING { $$ = STRING($1, @$); }
    | TK_BOZ_CONSTANT { $$ = BOZ($1, @$); }
    | TK_HOLLERITH { $$ = make_hollerith(p.m_a, @$, $1); }
    | ".true."  { $$ = TRUE($1, @$); }
    | ".false." { $$ = FALSE($1, @$); }
    | "(" data_complex_part "," data_complex_part ")" { $$ = COMPLEX($2, $4, @$); }

    ;

kind_arg_list
    : kind_arg_list "," kind_arg2 { $$ = $1; LIST_ADD($$, *$3); }
    | kind_arg2 { LIST_NEW($$); LIST_ADD($$, *$1); }
    ;

// A type parameter list with a `*`, `n=*` or `n=:` value, as in
// `allocate(t(4, n=*) :: x)`. Its values before the first such value are
// parsed as the arguments of a function reference, which `t(4` also begins,
// so that the grammar does not need to decide between the two before it sees
// a value that only a type parameter list can have. A type parameter list
// without such a value is parsed as a function reference.
type_param_spec_list
    : type_param_spec_star { LIST_NEW($$); LIST_ADD($$, *$1); }
    | fnarray_arg_list_opt "," type_param_spec_star {
            $$ = fnargs_to_kind_items(p.m_a, $1, p.diag); LIST_ADD($$, *$3); }
    | type_param_spec_list "," fnarray_arg {
            $$ = $1; LIST_ADD($$, fnarg_to_kind_item(*$3, p.diag)); }
    | type_param_spec_list "," type_param_spec_star { $$ = $1; LIST_ADD($$, *$3); }
    ;

type_param_spec_star
    : "*" { $$ = KIND_ARG1S(@$); }
    | id "=" "*" { $$ = KIND_ARG2S($1, @$); }
    | id "=" ":" { $$ = KIND_ARG2C($1, @$); }
    ;

kind_arg2
    : expr { $$ = KIND_ARG1($1, @$); }
    | "*" { $$ = KIND_ARG1S(@$); }
    | ":" { $$ = KIND_ARG1C(@$); }
    | id "=" expr { $$ = KIND_ARG2($1, $3, @$); }
    | id "=" "*" { $$ = KIND_ARG2S($1, @$); }
    | id "=" ":" { $$ = KIND_ARG2C($1, @$); }
    ;

var_modifiers
    : %empty { LIST_NEW($$); }
    | "::" { LIST_NEW($$); }
    | var_modifier_list "::" { $$ = $1; }
    ;

var_modifier_list
    : var_modifier_list "," var_modifier { $$=$1; LIST_ADD($$, $3); }
    | "," var_modifier { LIST_NEW($$); LIST_ADD($$, $2); }
    ;

var_modifier
    : KW_PARAMETER { $$ = SIMPLE_ATTR(Parameter, @$); }
    | KW_DIMENSION "(" array_comp_decl_list ")" { $$ = DIMENSION($3, @$); }
    | KW_DIMENSION { $$ = DIMENSION0(@$); }
    | KW_CODIMENSION "[" coarray_comp_decl_list "]" { $$ = CODIMENSION($3, @$); }
    | KW_ALLOCATABLE { $$ = SIMPLE_ATTR(Allocatable, @$); }
    | KW_ASYNCHRONOUS { $$ = SIMPLE_ATTR(Asynchronous, @$); }
    | KW_POINTER { $$ = SIMPLE_ATTR(Pointer, @$); }
    | KW_TARGET { $$ = SIMPLE_ATTR(Target, @$); }
    | KW_OPTIONAL { $$ = SIMPLE_ATTR(Optional, @$); }
    | KW_PROTECTED { $$ = SIMPLE_ATTR(Protected, @$); }
    | KW_SAVE { $$ = SIMPLE_ATTR(Save, @$); }
    | KW_SEQUENCE { $$ = SIMPLE_ATTR(Sequence, @$); }
    | KW_CONTIGUOUS { $$ = SIMPLE_ATTR(Contiguous, @$); }
    | KW_PASS { $$ = PASS(nullptr, @$); }
    | KW_PASS "(" id ")" { $$ = PASS($3, @$); }
    | KW_NOPASS { $$ = SIMPLE_ATTR(NoPass, @$); }
    | KW_PRIVATE { $$ = SIMPLE_ATTR(Private, @$); }
    | KW_PUBLIC { $$ = SIMPLE_ATTR(Public, @$); }
    | KW_ABSTRACT { $$ = SIMPLE_ATTR(Abstract, @$); }
    | KW_ENUMERATOR { $$ = SIMPLE_ATTR(Enumerator, @$); }
    | KW_EXTERNAL { $$ = SIMPLE_ATTR(External, @$); }
    | KW_INTENT "(" KW_IN ")" { $$ = INTENT(In, @$); }
    | KW_INTENT "(" KW_OUT ")" { $$ = INTENT(Out, @$); }
    | KW_INTENT "(" inout ")" { $$ = INTENT(InOut, @$); }
    | KW_INTRINSIC { $$ = SIMPLE_ATTR(Intrinsic, @$); }
    | KW_VALUE { $$ = SIMPLE_ATTR(Value, @$); }
    | KW_VOLATILE { $$ = SIMPLE_ATTR(Volatile, @$); }
    | KW_EXTENDS "(" id ")" { $$ = EXTENDS($3, @$); }
    | bind { $$ = BIND($1, @$); }
    | KW_KIND { $$ = SIMPLE_ATTR(Kind, @$); }
    | KW_LEN { $$ = SIMPLE_ATTR(Len, @$); }
    ;


integer_type_spec
    : KW_INTEGER { $$ = ATTR_TYPE(Integer, @$); }
    | KW_INTEGER "(" kind_arg_list ")" { $$ = ATTR_TYPE_KIND(Integer, $3, @$); }
    | KW_INTEGER "*" TK_INTEGER { $$ = ATTR_TYPE_INT(Integer, $3, @$); WARN_INTEGERSTAR($3, @$); }
    ;

intrinsic_type_spec
    : integer_type_spec { $$ = $1; }
    | KW_BYTE { $$ = ATTR_TYPE_EXPR(Integer, INT1(@$), @$); WARN_BYTE(@$); }
    | KW_CHARACTER { $$ = ATTR_TYPE(Character, @$); }
    | KW_CHARACTER "(" kind_arg_list ")" { $$ = ATTR_TYPE_KIND(Character, $3, @$); }
    | KW_CHARACTER "*" TK_INTEGER { $$ = ATTR_TYPE_INT(Character, $3, @$); WARN_CHARACTERSTAR($3, @$);}
    | KW_CHARACTER "*" "(" "*" ")" {
            $$ = ATTR_TYPE_STAR(Character, DoubleAsterisk, @$); }
    | KW_CHARACTER "*" "(" ":" ")" {
            $$ = ATTR_TYPE_KIND(Character, deferred_length(p.m_a, @$), @$); }
    | KW_CHARACTER "*" "(" expr ")" {
            $$ = ATTR_TYPE_EXPR(Character, $4, @$); WARN_CHARACTERSTAR_EXPR(@$); }
    | KW_REAL { $$ = ATTR_TYPE(Real, @$); }
    | KW_REAL "(" kind_arg_list ")" { $$ = ATTR_TYPE_KIND(Real, $3, @$); }
    | KW_REAL "*" TK_INTEGER { $$ = ATTR_TYPE_INT(Real, $3, @$); WARN_REALSTAR($3, @$); }
    | KW_COMPLEX { $$ = ATTR_TYPE(Complex, @$); }
    | KW_COMPLEX "(" kind_arg_list ")" { $$ = ATTR_TYPE_KIND(Complex, $3, @$); }
    | KW_COMPLEX "*" TK_INTEGER { $$ = ATTR_TYPE_INT(Complex, DIV2($3), @$); WARN_COMPLEXSTAR($3, @$); }
    | KW_LOGICAL { $$ = ATTR_TYPE(Logical, @$); }
    | KW_LOGICAL "(" kind_arg_list ")" { $$ = ATTR_TYPE_KIND(Logical, $3, @$); }
    | KW_LOGICAL "*" TK_INTEGER { $$ = ATTR_TYPE_INT(Logical, $3, @$); WARN_LOGICALSTAR($3, @$); }
    | KW_DOUBLE KW_PRECISION { $$ = ATTR_TYPE(DoublePrecision, @$); }
    | KW_DOUBLE_PRECISION { $$ = ATTR_TYPE(DoublePrecision, @$); }
    | KW_DOUBLE KW_COMPLEX { $$ = ATTR_TYPE(DoubleComplex, @$); }
    | KW_DOUBLE_COMPLEX { $$ = ATTR_TYPE(DoubleComplex, @$); }
    | KW_LIST "(" intrinsic_type_spec ")" { $$ = ATTR_TYPE_ATTR(List, $3, @$); }
    | KW_SET "(" intrinsic_type_spec ")" { $$ = ATTR_TYPE_ATTR(Set, $3, @$); }
    | KW_DICT "(" intrinsic_type_spec_list ")" { $$ = ATTR_TYPE_LIST(Dict, $3, @$); }
    | KW_TUPLE "(" intrinsic_type_spec_list ")" { $$ = ATTR_TYPE_LIST(Tuple, $3, @$); }
    ;

intrinsic_type_spec_list
    : intrinsic_type_spec_list "," intrinsic_type_spec { $$ = $1; LIST_ADD($$, $3); }
    | intrinsic_type_spec { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

declaration_type_spec
    : intrinsic_type_spec { $$ = $1; }
    | KW_TYPE "(" intrinsic_type_spec ")" %dprec 2 { $$ = ATTR_TYPE_ATTR(
        Type, $3, @$); }
    | KW_TYPE "(" id ")" %dprec 1 { $$ = ATTR_TYPE_NAME(Type, $3, @$); }
    | KW_TYPE "(" id "(" kind_arg_list ")" ")" %dprec 1 { $$ = ATTR_TYPE_NAME_KIND(Type, $3, $5, @$); }
    | KW_TYPE "(" "*" ")" { $$ = ATTR_TYPE_STAR(Type, Asterisk, @$); }
    | KW_CLASS "(" id ")" { $$ = ATTR_TYPE_NAME(Class, $3, @$); }
    | KW_CLASS "(" id "(" kind_arg_list ")" ")" { $$ = ATTR_TYPE_NAME_KIND(Class, $3, $5, @$); }
    | KW_CLASS "(" "*" ")" { $$ = ATTR_TYPE_STAR(Class, Asterisk, @$); }
    ;

var_type
    : declaration_type_spec { $$ = $1; }
    | KW_PROCEDURE "(" id ")" { $$ = ATTR_TYPE_NAME(Procedure, $3, @$); }
    | KW_PROCEDURE "(" ")" { $$ = ATTR_TYPE(Procedure, @$); }
    | KW_PROCEDURE "(" KW_INTEGER "(" kind_arg_list ")" ")" { $$ = ATTR_TYPE_ATTR(
        Procedure, ATTR_TYPE_KIND(Integer, $5, @$), @$); }
    | KW_PROCEDURE "(" KW_REAL "(" kind_arg_list ")" ")" { $$ = ATTR_TYPE_ATTR(
        Procedure, ATTR_TYPE_KIND(Real, $5, @$), @$); }
    | KW_PROCEDURE "(" KW_DOUBLE KW_PRECISION ")" { $$ = ATTR_TYPE_ATTR(
        Procedure, ATTR_TYPE(DoublePrecision, @$), @$); }
    | KW_PROCEDURE "(" KW_COMPLEX "(" kind_arg_list ")" ")" { $$ = ATTR_TYPE_ATTR(
        Procedure, ATTR_TYPE_KIND(Complex, $5, @$), @$); }
    | KW_PROCEDURE "(" KW_LOGICAL "(" kind_arg_list ")" ")" { $$ = ATTR_TYPE_ATTR(
        Procedure, ATTR_TYPE_KIND(Logical, $5, @$), @$); }
    | KW_PROCEDURE "(" KW_CHARACTER "(" kind_arg_list ")" ")" { $$ = ATTR_TYPE_ATTR(
        Procedure, ATTR_TYPE_KIND(Character, $5, @$), @$); }
    ;

var_sym_decl_list
    : var_sym_decl_list "," var_sym_decl { $$=$1; PLIST_ADD($$, $3); }
    | var_sym_decl { LIST_NEW($$); PLIST_ADD($$, $1); }
    ;

var_sym_decl
    : id { $$ = VAR_SYM_NAME($1, None, @$); }
    | "/" id "/" { $$ = VAR_SYM_NAME($2, Slash, @$); }
    | id "=" expr { $$ = VAR_SYM_DIM_INIT($1, nullptr, 0, $3, Equal, @$); }
    | id "=>" expr { $$ = VAR_SYM_DIM_INIT($1, nullptr, 0, $3, Arrow, @$); }
    | id "*" expr { $$ = VAR_SYM_DIM_LEN($1, nullptr, 0, $3, Asterisk, @$); }
    | id "*" expr "=" expr { $$ = VAR_SYM_DIM_LEN_INIT($1, nullptr, 0, $3, $5, Equal, @$); }
    | id "*" "(" "*" ")" { $$ = VAR_SYM_NAME($1, DoubleAsterisk, @$); }
    | id "*" "(" "*" ")" "=" expr { $$ = VAR_SYM_DIM_INIT($1, nullptr, 0, $7, DoubleAsterisk, @$); }
    | id "(" array_comp_decl_list ")" %dprec 1 { $$ = VAR_SYM_DIM($1, $3.p, $3.n, None, @$); }
    | id "(" array_comp_decl_list ")" "*" expr %dprec 1 {
            $$ = VAR_SYM_DIM_LEN($1, $3.p, $3.n, $6, Asterisk, @$); }
    | id "(" array_comp_decl_list ")" "*" "(" "*" ")" {
            $$ = VAR_SYM_DIM($1, $3.p, $3.n, DoubleAsterisk, @$); }
    | id "(" array_comp_decl_list ")" "*" "(" "*" ")" "=" expr {
            $$ = VAR_SYM_DIM_INIT($1, $3.p, $3.n, $10, DoubleAsterisk, @$); }
    | id "(" array_comp_decl_list ")" "=" expr {
            $$ = VAR_SYM_DIM_INIT($1, $3.p, $3.n, $6, Equal, @$); }
    | id "(" array_comp_decl_list ")" "*" expr "=" expr {
            $$ = VAR_SYM_DIM_LEN_INIT($1, $3.p, $3.n, $6, $8, Equal, @$); }
    | id "(" array_comp_decl_list ")" "=>" expr {
            $$ = VAR_SYM_DIM_INIT($1, $3.p, $3.n, $6, Arrow, @$); }
    | id "[" coarray_comp_decl_list "]" {
            $$ = VAR_SYM_CODIM($1, $3.p, $3.n, None, @$); }
    | id "[" coarray_comp_decl_list "]" "=" expr {
            $$ = VAR_SYM_CODIM_INIT($1, $3.p, $3.n, $6, Equal, @$); }
    | id "(" array_comp_decl_list ")" "[" coarray_comp_decl_list "]" {
            $$ = VAR_SYM_DIM_CODIM($1, $3.p, $3.n, $6.p, $6.n, None, @$); }
    | id "(" array_comp_decl_list ")" "[" coarray_comp_decl_list "]" "=" expr {
            $$ = VAR_SYM_DIM_CODIM_INIT($1, $3.p, $3.n, $6.p, $6.n, $9, Equal, @$); }
    | id "/" data_stmt_value_list "/" {
            $$ = VAR_SYM_DIM_INIT($1, nullptr, 0,
                 SLASH_INIT_EXPR($3, @$), SlashInit, @$); }
    | id "(" array_comp_decl_list ")" "/" data_stmt_value_list "/" %dprec 1 {
            $$ = VAR_SYM_DIM_INIT($1, $3.p, $3.n,
                 SLASH_INIT_EXPR($6, @$), SlashInit, @$); }
    | decl_spec %dprec 2 { $$ = VAR_SYM_SPEC($1, None, @$); }
    ;

decl_spec
    : KW_OPERATOR "(" operator_type ")" { $$ = DECL_OP($3, @$); }
    | KW_OPERATOR "(" "/)" { $$ = DECL_OP(OPERATOR(DIV, @$), @$); }
    | KW_OPERATOR "(" TK_DEF_OP ")" { $$ = DECL_DEFOP($3, @$); }
    | KW_ASSIGNMENT "(" "=" ")" { $$ = DECL_ASSIGNMENT(@$); }
    ;

array_comp_decl_list
    : array_comp_decl_list "," array_comp_decl { $$ = $1; PLIST_ADD($$, $3); }
    | array_comp_decl { LIST_NEW($$); PLIST_ADD($$, $1); }
    ;

array_comp_decl
    : expr           { $$ = ARRAY_COMP_DECL1d($1, @$); }
    | expr ":" expr  { $$ = ARRAY_COMP_DECL2d($1, $3, @$); }
    | expr ":"       { $$ = ARRAY_COMP_DECL3d($1, @$); }
    | ":" expr       { $$ = ARRAY_COMP_DECL4d($2, @$); }
    | ":"            { $$ = ARRAY_COMP_DECL5d(@$); }
    | "*"            { $$ = ARRAY_COMP_DECL6d(@$); }
    | expr ":" "*"   { $$ = ARRAY_COMP_DECL7d($1, @$); }
    | TK_DBL_DOT     { $$ = ARRAY_COMP_DECL8d(@$); }
    ;

coarray_comp_decl_list
    : coarray_comp_decl_list "," coarray_comp_decl { $$ = $1; PLIST_ADD($$, $3); }
    | coarray_comp_decl { LIST_NEW($$); PLIST_ADD($$, $1); }
    ;

coarray_comp_decl
    : expr           { $$ = COARRAY_COMP_DECL1d($1, @$); }
    | expr ":" expr  { $$ = COARRAY_COMP_DECL2d($1, $3, @$); }
    | expr ":"       { $$ = COARRAY_COMP_DECL3d($1, @$); }
    | ":" expr       { $$ = COARRAY_COMP_DECL4d($2, @$); }
    | ":"            { $$ = COARRAY_COMP_DECL5d(@$); }
    | "*"            { $$ = COARRAY_COMP_DECL6d(@$); }
    | expr ":" "*"   { $$ = COARRAY_COMP_DECL7d($1, @$); }
    ;


// -----------------------------------------------------------------------------
// Control flow

statements
    : statements statement { $$ = $1; LIST_ADD_STMT_END($$, $2); }
    | %empty { LIST_NEW($$); }
    ;

sep
    : sep sep_one { $$ = sep_add(p.m_a, $1, @1, $2, @2); }
    | sep_one { $$ = sep_new(p.m_a, $1); }
    ;

sep_one
    : TK_NEWLINE { $$ = nullptr; }
    | TK_COMMENT { $$ = COMMENT($1, @$); }
    | TK_EOLCOMMENT { $$ = EOLCOMMENT($1, @$); }
    | ";" { $$ = SEMICOLON(@$); }
    ;

decl_statements
    : decl_statements decl_statement { $$ = $1; LIST_ADD($$, $2); }
    | decl_statements statement { $$ = $1; LIST_ADD_STMT_END($$, $2); }
    | decl_statements deferred_type_decl { $$ = LIST_EXTEND(p.m_a, $1, $2); }
    | decl_statements instantiate { $$ = LIST_EXTEND(p.m_a, $1, $2); }
    | %empty { LIST_NEW($$); }
    | decl_statements error sep_one { $$ = $1; }
    ;

decl_statement
    : var_decl
    | deferred_const_decl
    | interface_decl
    | derived_type_decl
    | deferred_proc_decl
    | union_type_decl
    | enum_decl
    | template_decl
    | requirement_decl
    | require_decl
    | use_statement
    | import_statement
    | implicit_statement
    ;

statement
    : statement1 sep { $$ = $1; TRIVIA_(STMT_END_STMT($$), TRIVIA_AFTER($2, @$)); }
    | TK_LABEL statement1 sep { $$ = $2;
            LABEL(STMT_END_STMT($$), $1); TRIVIA_(STMT_END_STMT($$), TRIVIA_AFTER($3, @$)); }
    ;

statement1
    : single_line_statement { $$ = STMT_END($1, 0, @$); }
    | multi_line_statement { $$ = $1; }
    ;

// Top-level script units give expr a higher precedence than a statement, so
// the statements listed there are recognized on their own and are not reached
// here. Every other statement keeps the previous precedence. A labeled
// statement is unchanged: a label cannot be an expression.
interactive_statement
    : interactive_statement1 sep { $$ = $1; TRIVIA_($$, TRIVIA_AFTER($2, @$)); }
    | TK_LABEL statement1 sep { $$ = STMT_END_STMT($2);
            LABEL($$, $1); TRIVIA_($$, TRIVIA_AFTER($3, @$)); }
    ;

interactive_statement1
    : other_single_line_statement { $$ = $1; }
    | multi_line_statement { $$ = STMT_END_STMT($1); }
    ;

// Moved out of other_single_line_statement so that an interactive cell cannot
// reach them through interactive_statement1, where they would conflict with the
// top-level expression a second time.
single_line_statement
    : allocate_statement
    | deallocate_statement
    | nullify_statement
    | open_statement
    | close_statement
    | rewind_statement
    | backspace_statement
    | endfile_statement
    | flush_statement
    | wait_statement
    | inquire_statement
    | read_statement
    | write_statement
    | other_single_line_statement
    ;

other_single_line_statement
    : assign_statement
    | assignment_statement
    | associate_statement
    | continue_statement
    | cycle_statement
    | entry_statement
    | error_stop_statement
    | event_post_statement
    | event_wait_statement
    | notify_wait_statement
    | exit_statement
    | forall_statement_single
    | format_statement
    | data_statement
    | form_team_statement
    | goto_statement
    | if_statement_single
    | include_statement
    | pause_statement
    | pragma_statement
    | print_statement
    | return_statement
    | stop_statement
    | subroutine_call
    | sync_all_statement
    | sync_images_statement
    | sync_memory_statement
    | sync_team_statement
    | where_statement_single
    ;

multi_line_statement
    : multi_line_statement0 { $$ = $1; }
    | id ":" multi_line_statement0 id { $$ = STMT_NAME($1, $4, $3); }
    ;

multi_line_statement0
    : associate_block { $$ = STMT_END($1, 0, @$); }
    | block_statement { $$ = STMT_END($1, 0, @$); }
    | change_team_statement { $$ = STMT_END($1, 0, @$); }
    | critical_statement { $$ = STMT_END($1, 0, @$); }
    | do_statement { $$ = STMT_END($1, 0, @$); }
    | forall_statement { $$ = STMT_END($1, 0, @$); }
    | if_statement { $$ = $1; }
    | select_statement { $$ = $1; }
    | select_type_statement { $$ = $1; }
    | select_rank_statement { $$ = $1; }
    | where_statement { $$ = STMT_END($1, 0, @$); }
    | while_statement { $$ = STMT_END($1, 0, @$); }
    ;

assign_statement
    : KW_ASSIGN TK_INTEGER KW_TO id { $$ = ASSIGN(INTEGER3($2), $4, @$); }
    ;

assignment_statement
    : expr "=" expr { $$ = ASSIGNMENT($1, $3, @$); }
    | expr ":=" expr { $$ = INFER_ASSIGNMENT($1, $3, @$); }
    ;

goto_statement
    : goto TK_INTEGER { $$ = GOTO($2, @$); }
    | goto "(" expr_list ")" expr { $$ = GOTO1($3, $5, @$); }
    | goto "(" expr_list ")" "," expr { $$ = GOTO1($3, $6, @$); }
    | goto id { $$ = GOTO2($2, @$); }
    | goto id "(" expr_list ")" { $$ = GOTO3($2, $4, @$); }
    | goto id "," "(" expr_list ")" { $$ = GOTO3($2, $5, @$); }
    ;

goto
    : KW_GO KW_TO
    | KW_GOTO
    ;

associate_statement
    : expr "=>" expr { $$ = ASSOCIATE($1, $3, @$); }
    ;

associate_block
    : KW_ASSOCIATE "(" var_sym_decl_list ")" sep statements end_associate {
        $$ = ASSOCIATE_BLOCK($3, TRIVIA_AFTER($5, @$), $6, @$); }
    ;

block_statement
    : KW_BLOCK sep decl_statements
        end_block { $$ = BLOCK(TRIVIA_AFTER($2, @$), $3, @$); }
    ;

allocate_statement
    : KW_ALLOCATE "(" fnarray_arg_list_opt ")" {
            $$ = ALLOCATE_STMT($3, @$); }
    | KW_ALLOCATE "(" id "(" type_param_spec_list ")" "::" fnarray_arg_list_opt ")" {
            $$ = ALLOCATE_STMT_TYPE_SPEC(
                ATTR_TYPE_NAME_KIND(Type, $3, $5, SPAN(@3, @6)), $8, @$); }
    ;

deallocate_statement
    : KW_DEALLOCATE "(" fnarray_arg_list_opt ")" {
            $$ = DEALLOCATE_STMT($3, @$); }
    ;

subroutine_call
    : KW_CALL id "(" fnarray_arg_list_opt ")" {
            $$ = SUBROUTINE_CALL($2, $4, @$); }
    | KW_CALL struct_member_star id "(" fnarray_arg_list_opt ")" {
            $$ = SUBROUTINE_CALL1($2, $3, $5, @$); }
    | KW_CALL id {
            $$ = SUBROUTINE_CALL2($2, @$); }
    | KW_CALL struct_member_star id {
            $$ = SUBROUTINE_CALL3($2, $3, @$); }
    | KW_CALL id "{" instantiate_symbol_list "}" "(" fnarray_arg_list_opt ")" {
            $$ = SUBROUTINE_CALL4($2, $4, $7, @$); }
    ;

pragma_statement
    : TK_OMP     { $$ = OMP_PRAGMA2(p.m_a, @$, $1.c_str(p.m_a)); }
    | TK_OMP_END { $$ = OMP_PRAGMA($1, @$); }
    ;

print_statement
    : KW_PRINT format               { $$ = PRINT0($2,    @$); }
    | KW_PRINT format ","           { $$ = PRINT0($2,    @$); }
    | KW_PRINT format "," expr_list { $$ = PRINT($2, $4, @$); }
    ;

format
    : expr { $$ = $1; }
    | "*" { $$ = nullptr; }
    ;

open_statement
    : KW_OPEN "(" write_arg_list ")" { $$ = OPEN($3, @$); }
    ;

close_statement
    : KW_CLOSE "(" write_arg_list ")" { $$ = CLOSE($3, @$); }
    ;

write_arg_list
    : write_arg_list "," write_arg2 { $$ = $1; PLIST_ADD($$, $3); }
    | write_arg2 { LIST_NEW($$); PLIST_ADD($$, $1); }
    ;

write_arg2
    : write_arg { WRITE_ARG1($$, $1); }
    | id "=" write_arg { WRITE_ARG2($$, $1, $3); }
    ;

write_arg
    : expr { $$ = $1; }
    | "*" { $$ = nullptr; }
    ;

write_statement
    : KW_WRITE "(" write_arg_list ")" expr_list { $$ = WRITE($3, $5, @$); }
    | KW_WRITE "(" write_arg_list ")" "," expr_list { $$ = WRITE($3, $6, @$); }
    | KW_WRITE "(" write_arg_list ")" { $$ = WRITE0($3, @$); }
    ;

read_format_expr
    : designator { $$ = $1; }
    | TK_INTEGER { $$ = INTEGER($1, @$); }
    | TK_STRING { $$ = STRING($1, @$); }
    | read_format_expr "+" expr { $$ = ADD($1, $3, @$); }
    | read_format_expr "-" expr { $$ = SUB($1, $3, @$); }
    | read_format_expr "*" expr { $$ = MUL($1, $3, @$); }
    | read_format_expr "/" expr { $$ = DIV($1, $3, @$); }
    | read_format_expr "**" expr { $$ = POW($1, $3, @$); }
    | read_format_expr "//" expr { $$ = STRCONCAT($1, $3, @$); }
    | read_format_expr "==" expr { $$ = EQ($1, $3, @$); }
    | read_format_expr "/=" expr { $$ = NE($1, $3, @$); }
    | read_format_expr "<" expr { $$ = LT($1, $3, @$); }
    | read_format_expr "<=" expr { $$ = LE($1, $3, @$); }
    | read_format_expr ">" expr { $$ = GT($1, $3, @$); }
    | read_format_expr ">=" expr { $$ = GE($1, $3, @$); }
    | read_format_expr ".and." expr { $$ = AND($1, $3, @$); }
    | read_format_expr ".or." expr { $$ = OR($1, $3, @$); }
    | read_format_expr ".xor." expr { $$ = XOR($1, $3, @$); }
    | read_format_expr ".eqv." expr { $$ = EQV($1, $3, @$); }
    | read_format_expr ".neqv." expr { $$ = NEQV($1, $3, @$); }
    | read_format_expr TK_DEF_OP expr { $$ = DEFOP($1, $2, $3, @$); }
    ;

read_statement
    : KW_READ "(" write_arg_list ")" expr_list { $$ = READ($3, $5, @$); }
    | KW_READ "(" write_arg_list ")" "," expr_list { $$ = READ($3, $6, @$); }
    | KW_READ "(" write_arg_list ")" { $$ = READ0($3, @$); }
    | KW_READ "*" "," expr_list_opt { $$ = READ3($4, @$); }
    | KW_READ "*" { $$ = READ6(@$); }
    | KW_READ read_format_expr "," expr_list { $$ = READ2($2, $4, @$); }
    | KW_READ read_format_expr { $$ = READ4($2, @$); }
    ;

nullify_statement
    : KW_NULLIFY "(" write_arg_list ")" {
            $$ = NULLIFY($3, @$); }
    ;

include_statement
    : KW_INCLUDE TK_STRING { $$ = INCLUDE($2, @$); }
    ;

inquire_statement
    : KW_INQUIRE "(" write_arg_list ")" expr_list { $$ = INQUIRE($3, $5, @$); }
    | KW_INQUIRE "(" write_arg_list ")" { $$ = INQUIRE0($3, @$); }
    ;

// Scalar integer expression for short-form REWIND, BACKSPACE, ENDFILE, and
// FLUSH without parentheses (Fortran R1224/R1225/R1226/R1228). Excludes a
// leading "(" (handled by the parenthesized specifier-list form) and leading
// unary "+"/"-" (which would conflict with `expr` in `script_unit` when a
// variable is named `rewind`, `backspace`, `endfile`, or `flush`). Mirrors
// all binary operators of `expr` so Bison preserves Fortran operator
// precedence identically to `expr`.
file_unit_expr
    : designator { $$ = $1; }
    | TK_INTEGER { $$ = INTEGER($1, @$); }
    | file_unit_expr "+" expr { $$ = ADD($1, $3, @$); }
    | file_unit_expr "-" expr { $$ = SUB($1, $3, @$); }
    | file_unit_expr "*" expr { $$ = MUL($1, $3, @$); }
    | file_unit_expr "/" expr { $$ = DIV($1, $3, @$); }
    | file_unit_expr "**" expr { $$ = POW($1, $3, @$); }
    | file_unit_expr "//" expr { $$ = STRCONCAT($1, $3, @$); }
    | file_unit_expr "==" expr { $$ = EQ($1, $3, @$); }
    | file_unit_expr "/=" expr { $$ = NE($1, $3, @$); }
    | file_unit_expr "<" expr { $$ = LT($1, $3, @$); }
    | file_unit_expr "<=" expr { $$ = LE($1, $3, @$); }
    | file_unit_expr ">" expr { $$ = GT($1, $3, @$); }
    | file_unit_expr ">=" expr { $$ = GE($1, $3, @$); }
    | file_unit_expr ".and." expr { $$ = AND($1, $3, @$); }
    | file_unit_expr ".or." expr { $$ = OR($1, $3, @$); }
    | file_unit_expr ".xor." expr { $$ = XOR($1, $3, @$); }
    | file_unit_expr ".eqv." expr { $$ = EQV($1, $3, @$); }
    | file_unit_expr ".neqv." expr { $$ = NEQV($1, $3, @$); }
    | file_unit_expr TK_DEF_OP expr { $$ = DEFOP($1, $2, $3, @$); }
    ;

rewind_statement
    : KW_REWIND "(" write_arg_list ")" { $$ = REWIND($3, @$); }
    | KW_REWIND file_unit_expr { $$ = REWIND2($2, @$); }
    ;

backspace_statement
    : KW_BACKSPACE "(" write_arg_list ")" { $$ = BACKSPACE($3, @$); }
    | KW_BACKSPACE file_unit_expr { $$ = BACKSPACE2($2, @$); }
    ;

flush_statement
    : KW_FLUSH "(" write_arg_list ")" { $$ = FLUSH($3, @$); }
    | KW_FLUSH file_unit_expr { $$ = FLUSH2($2, @$); }
    ;

wait_statement
    : KW_WAIT "(" write_arg_list ")" { $$ = WAIT($3, @$); }
    ;

endfile_statement
    : end_file "(" write_arg_list ")" { $$ = ENDFILE($3, @$); }
    | end_file file_unit_expr { $$ = ENDFILE2($2, @$); }
    ;

end_file
    : KW_END_FILE
    | KW_ENDFILE
    ;

if_statement
    : KW_IF "(" expr ")" KW_THEN id_opt sep statements endif {
            $$ = IF1($3, TRIVIA_AFTER($7, @$), $8, $9, @9, @$); }
    | KW_IF "(" expr ")" KW_THEN id_opt sep statements
        KW_ELSE id_opt sep statements endif {
            $$ = IF2($3, TRIVIA($7, $11, @$), $8, $12, $13, @13, @$); }
    | KW_IF "(" expr ")" KW_THEN id_opt sep statements KW_ELSE if_statement {
            $$ = IF3($3, TRIVIA_AFTER($7, @$), $8, $10, @$); }
    | KW_IF "(" expr ")" KW_THEN id_opt sep statements elseif_block {
            $$ = IF3($3, TRIVIA_AFTER($7, @$), $8, $9, @$); }
    ;

if_statement_single
    : KW_IF "(" expr ")" single_line_statement {
            $$ = IFSINGLE($3, $5, @$); }
    | KW_IF "(" expr ")" TK_INTEGER "," TK_INTEGER "," TK_INTEGER {
            $$ = IFARITHMETIC($3, INTEGER3($5), INTEGER3($7), INTEGER3($9), @$); }
    ;

elseif_block
    : KW_ELSEIF "(" expr ")" KW_THEN id_opt sep statements endif {
            $$ = IF1($3, TRIVIA_AFTER($7, @$), $8, $9, @9, @$); }
    | KW_ELSEIF "(" expr ")" KW_THEN id_opt sep statements
        KW_ELSE id_opt sep statements endif {
            $$ = IF2($3, TRIVIA($7, $11, @$), $8, $12, $13, @13, @$); }
    | KW_ELSEIF "(" expr ")" KW_THEN id_opt sep statements KW_ELSE if_statement {
            $$ = IF3($3, TRIVIA_AFTER($7, @$), $8, $10, @$); }
    | KW_ELSEIF "(" expr ")" KW_THEN id_opt sep statements elseif_block {
            $$ = IF3($3, TRIVIA_AFTER($7, @$), $8, $9, @$); }
    ;

where_statement
    : KW_WHERE "(" expr ")" sep statements elsewhere_block {
            $$ = WHERE3($3, TRIVIA_AFTER($5, @$), $6, $7, @$); }
    | KW_WHERE "(" expr ")" sep statements KW_ELSEWHERE id_opt sep statements
        endwhere {
            $$ = WHERE2($3, TRIVIA($5, $9, @$), $6, $10, @$); }
    | KW_WHERE "(" expr ")" sep statements KW_ELSE KW_WHERE id_opt sep
        statements endwhere {
            $$ = WHERE2($3, TRIVIA($5, $10, @$), $6, $11, @$); }
    | KW_WHERE "(" expr ")" sep statements endwhere {
            $$ = WHERE1($3, TRIVIA_AFTER($5, @$), $6, @$); }
    ;

where_statement_single
    : KW_WHERE "(" expr ")" assignment_statement { $$ = WHERESINGLE($3, $5, @$); }
    ;

elsewhere_block
    : KW_ELSEWHERE "(" expr ")" id_opt sep statements elsewhere_block {
            $$ = WHERE3($3, TRIVIA_AFTER($6, @$), $7, $8, @$); }
    | KW_ELSE KW_WHERE "(" expr ")" id_opt sep statements elsewhere_block {
            $$ = WHERE3($4, TRIVIA_AFTER($7, @$), $8, $9, @$); }
    | KW_ELSEWHERE "(" expr ")" id_opt sep statements KW_ELSEWHERE id_opt sep
        statements endwhere {
            $$ = WHERE2($3, TRIVIA($6, $10, @$), $7, $11, @$); }
    | KW_ELSEWHERE "(" expr ")" id_opt sep statements KW_ELSE KW_WHERE id_opt
        sep statements endwhere {
            $$ = WHERE2($3, TRIVIA($6, $11, @$), $7, $12, @$); }
    | KW_ELSE KW_WHERE "(" expr ")" id_opt sep statements KW_ELSEWHERE id_opt
        sep statements endwhere {
            $$ = WHERE2($4, TRIVIA($7, $11, @$), $8, $12, @$); }
    | KW_ELSE KW_WHERE "(" expr ")" id_opt sep statements KW_ELSE KW_WHERE
        id_opt sep statements endwhere {
            $$ = WHERE2($4, TRIVIA($7, $12, @$), $8, $13, @$); }
    | KW_ELSEWHERE "(" expr ")" id_opt sep statements endwhere {
            $$ = WHERE1($3, TRIVIA_AFTER($6, @$), $7, @$); }
    | KW_ELSE KW_WHERE "(" expr ")" id_opt sep statements endwhere {
            $$ = WHERE1($4, TRIVIA_AFTER($7, @$), $8, @$); }
    ;

select_statement
    : KW_SELECT KW_CASE "(" expr ")" sep case_statements_end {
            $$ = SELECT($4, TRIVIA_AFTER($6, @$), $7, @$); }
    | KW_SELECT_CASE "(" expr ")" sep case_statements_end {
            $$ = SELECT($3, TRIVIA_AFTER($5, @$), $6, @$); }
    ;

case_statements_end
    : end_select_stmt {
            $$ = SELECT_BODY_END_EMPTY($1, @1); }
    | case_statements KW_CASE "(" case_conditions ")" id_opt sep statements
        end_select_stmt {
            $$ = SELECT_BODY_END($1,
                CASE_STMT($4, TRIVIA_AFTER($7, SPAN(@2, @8)), $8, SPAN(@2, @8)),
                $9, @9); }
    | case_statements KW_CASE KW_DEFAULT id_opt sep statements
        end_select_stmt {
            $$ = SELECT_BODY_END($1,
                CASE_STMT_DEFAULT(TRIVIA_AFTER($5, SPAN(@2, @6)), $6, SPAN(@2, @6)),
                $7, @7); }
    ;

case_statements
    : case_statements case_statement { $$ = $1; LIST_ADD($$, $2); }
    | %empty { LIST_NEW($$); }
    ;

case_statement
    : KW_CASE "(" case_conditions ")" id_opt sep statements {
            $$ = CASE_STMT($3, TRIVIA_AFTER($6, @$), $7, @$); }
    | KW_CASE KW_DEFAULT id_opt sep statements { $$ = CASE_STMT_DEFAULT(TRIVIA_AFTER($4, @$), $5, @$); }
    ;

case_conditions
    : case_conditions "," case_condition { $$ = $1; LIST_ADD($$, $3); }
    | case_condition { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

case_condition
    : expr { $$ = CASE_EXPR($1, @$); }
    | expr ":" { $$ = CASE_RANGE1($1, @$); }
    | ":" expr { $$ = CASE_RANGE2($2, @$); }
    | expr ":" expr { $$ = CASE_RANGE3($1, $3, @$); }
    ;

select_rank_statement
    : select_rank "(" expr ")" sep select_rank_case_stmts_end {
            $$ = SELECT_RANK1($3, TRIVIA_AFTER($5, @$), $6, @$); }
    | select_rank "(" id "=>" expr ")" sep select_rank_case_stmts_end {
            $$ = SELECT_RANK2($3, $5, TRIVIA_AFTER($7, @$), $8, @$); }
    ;

select_rank
    : KW_SELECT KW_RANK
    | KW_SELECT_RANK
    ;

select_rank_case_stmts_end
    : end_select_stmt {
            $$ = SELECT_BODY_END_EMPTY($1, @1); }
    | select_rank_case_stmts KW_RANK "(" expr ")" id_opt sep statements
        end_select_stmt {
            $$ = SELECT_BODY_END($1,
                RANK_EXPR($4, TRIVIA_AFTER($7, SPAN(@2, @8)), $8, SPAN(@2, @8)),
                $9, @9); }
    | select_rank_case_stmts KW_RANK "(" "*" ")" id_opt sep statements
        end_select_stmt {
            $$ = SELECT_BODY_END($1,
                RANK_STAR(TRIVIA_AFTER($7, SPAN(@2, @8)), $8, SPAN(@2, @8)),
                $9, @9); }
    | select_rank_case_stmts KW_RANK KW_DEFAULT id_opt sep statements
        end_select_stmt {
            $$ = SELECT_BODY_END($1,
                RANK_DEFAULT(TRIVIA_AFTER($5, SPAN(@2, @6)), $6, SPAN(@2, @6)),
                $7, @7); }
    ;

select_rank_case_stmts
    : select_rank_case_stmts select_rank_case_stmt { $$ = $1; LIST_ADD($$, $2); }
    | %empty { LIST_NEW($$); }
    ;

select_rank_case_stmt
    : KW_RANK "(" expr ")" id_opt sep statements { $$ = RANK_EXPR($3, TRIVIA_AFTER($6, @$), $7, @$); }
    | KW_RANK "(" "*" ")" id_opt sep statements { $$ = RANK_STAR(TRIVIA_AFTER($6, @$), $7, @$); }
    | KW_RANK KW_DEFAULT id_opt sep statements { $$ = RANK_DEFAULT(TRIVIA_AFTER($4, @$), $5, @$); }
    ;

select_type_statement
    : select_type "(" expr ")" sep select_type_body_statements_end {
            $$ = SELECT_TYPE1($3, TRIVIA_AFTER($5, @$), $6, @$); }
    | select_type "(" id "=>" expr ")" sep select_type_body_statements_end {
            $$ = SELECT_TYPE2($3, $5, TRIVIA_AFTER($7, @$), $8, @$); }
    ;

select_type
    : KW_SELECT KW_TYPE
    | KW_SELECT_TYPE
    ;

select_type_body_statements_end
    : end_select_stmt {
            $$ = SELECT_BODY_END_EMPTY($1, @1); }
    | select_type_body_statements KW_TYPE KW_IS "(" TK_NAME ")" sep statements
        end_select_stmt {
            $$ = SELECT_BODY_END($1,
                TYPE_STMTNAME($5, TRIVIA_AFTER($7, SPAN(@2, @8)), $8, SPAN(@2, @8)),
                $9, @9); }
    | select_type_body_statements KW_TYPE KW_IS "(" TK_NAME "(" kind_arg_list ")" ")" sep statements
        end_select_stmt {
            $$ = SELECT_BODY_END($1,
                TYPE_STMTVAR(ATTR_TYPE_NAME_KIND(Type, SYMBOL($5, @5), $7, SPAN(@2, @11)),
                    TRIVIA_AFTER($10, SPAN(@2, @11)), $11, SPAN(@2, @11)),
                $12, @12); }
    | select_type_body_statements KW_TYPE KW_IS "(" var_type ")" sep statements
        end_select_stmt {
            $$ = SELECT_BODY_END($1,
                TYPE_STMTVAR($5, TRIVIA_AFTER($7, SPAN(@2, @8)), $8, SPAN(@2, @8)),
                $9, @9); }
    | select_type_body_statements KW_CLASS KW_IS "(" id ")" sep statements
        end_select_stmt {
            $$ = SELECT_BODY_END($1,
                CLASS_STMT($5, TRIVIA_AFTER($7, SPAN(@2, @8)), $8, SPAN(@2, @8)),
                $9, @9); }
    | select_type_body_statements KW_CLASS KW_IS "(" id "(" kind_arg_list ")" ")" sep statements
        end_select_stmt {
            $$ = SELECT_BODY_END($1,
                TYPE_STMTVAR(ATTR_TYPE_NAME_KIND(Class, $5, $7, SPAN(@5, @8)),
                    TRIVIA_AFTER($10, SPAN(@2, @11)), $11, SPAN(@2, @11)),
                $12, @12); }
    | select_type_body_statements KW_CLASS KW_DEFAULT sep statements
        end_select_stmt {
            $$ = SELECT_BODY_END($1,
                CLASS_DEFAULT(TRIVIA_AFTER($4, SPAN(@2, @5)), $5, SPAN(@2, @5)),
                $6, @6); }
    ;

select_type_body_statements
    : select_type_body_statements select_type_body_statement {
                        $$ = $1; LIST_ADD($$, $2); }
    | %empty { LIST_NEW($$); }
    ;

select_type_body_statement
    : KW_TYPE KW_IS "(" TK_NAME ")" sep statements { $$ = TYPE_STMTNAME($4, TRIVIA_AFTER($6, @$), $7, @$); }
    | KW_TYPE KW_IS "(" TK_NAME "(" kind_arg_list ")" ")" sep statements {
            $$ = TYPE_STMTVAR(ATTR_TYPE_NAME_KIND(Type, SYMBOL($4, @4), $6, @$),
                TRIVIA_AFTER($9, @$), $10, @$); }
    | KW_TYPE KW_IS "(" var_type ")" sep statements { $$ = TYPE_STMTVAR($4, TRIVIA_AFTER($6, @$), $7, @$); }
    | KW_CLASS KW_IS "(" id ")" sep statements { $$ = CLASS_STMT($4, TRIVIA_AFTER($6, @$), $7, @$); }
    | KW_CLASS KW_IS "(" id "(" kind_arg_list ")" ")" sep statements {
            $$ = TYPE_STMTVAR(ATTR_TYPE_NAME_KIND(Class, $4, $6, SPAN(@4, @7)),
                TRIVIA_AFTER($9, @$), $10, @$); }
    | KW_CLASS KW_DEFAULT sep statements { $$ = CLASS_DEFAULT(TRIVIA_AFTER($3, @$), $4, @$); }
    ;

while_statement
    : KW_DO comma_opt KW_WHILE "(" expr ")" sep statements enddo {
            $$ = WHILE($5, TRIVIA_AFTER($7, @$), $8, $9, @9, @$); }
    | KW_DOWHILE "(" expr ")" sep statements enddo {
            $$ = WHILE($3, TRIVIA_AFTER($5, @$), $6, $7, @7, @$); }
    ;

do_statement
    : KW_DO sep statements enddo {
            $$ = DO1(TRIVIA_AFTER($2, @$), $3, $4, @$); }
    | KW_DO TK_INTEGER sep statements enddo {
            $$ = labeled_endless_loop(p.m_a, p.diag, @$, INTEGER3($2),
                TRIVIA_AFTER($3, @$), $4); }
    | KW_DO comma_opt id "=" expr "," expr sep statements enddo {
            $$ = DO2($3, $5, $7, TRIVIA_AFTER($8, @$), $9, $10, @$); }
    | KW_DO comma_opt id "=" expr "," expr "," expr sep statements enddo {
            $$ = DO3($3, $5, $7, $9, TRIVIA_AFTER($10, @$), $11, $12, @$); }
    | KW_DO comma_opt id ":=" expr "," expr sep statements enddo {
            $$ = inferred_do_loop(p.m_a, @$, $3, $5, $7, nullptr,
                TRIVIA_AFTER($8, @$), $9, $10); }
    | KW_DO comma_opt id ":=" expr "," expr "," expr sep statements enddo {
            $$ = inferred_do_loop(p.m_a, @$, $3, $5, $7, $9,
                TRIVIA_AFTER($10, @$), $11, $12); }
    | KW_DO TK_INTEGER comma_opt id "=" expr "," expr sep statements enddo {
            $$ = DO2_LABEL(INTEGER3($2), $4, $6, $8, TRIVIA_AFTER($9, @$), $10, $11, @$); }
    | KW_DO TK_INTEGER comma_opt id "=" expr "," expr "," expr sep statements enddo {
            $$ = DO3_LABEL(INTEGER3($2), $4, $6, $8, $10, TRIVIA_AFTER($11, @$), $12, $13, @$); }
    | KW_DO TK_INTEGER comma_opt KW_WHILE "(" expr ")" sep statements enddo {
            $$ = labeled_while_loop(p.m_a, p.diag, @$, INTEGER3($2), $6,
                TRIVIA_AFTER($8, @$), $9, $10, @10); }
    | KW_DO comma_opt KW_CONCURRENT "(" concurrent_control_list ")"
        concurrent_locality_star sep statements enddo {
            $$ = DO_CONCURRENT1($5, $7, TRIVIA_AFTER($8, @$), $9, @$); }
    | KW_DO comma_opt KW_CONCURRENT "(" concurrent_control_list "," expr ")"
        concurrent_locality_star sep statements enddo {
            $$ = DO_CONCURRENT2($5, $7, $9, TRIVIA_AFTER($10, @$), $11, @$); }
    ;

concurrent_control_list
    : concurrent_control_list "," concurrent_control {
        $$ = $1; LIST_ADD($$, $3); }
    | concurrent_control { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

concurrent_control
    : id "=" expr ":" expr {
            $$ = CONCURRENT_CONTROL1(nullptr, $1, $3, $5, @$); }
    | id "=" expr ":" expr ":" expr {
            $$ = CONCURRENT_CONTROL2(nullptr, $1, $3, $5, $7, @$); }
    | declaration_type_spec "::" id "=" expr ":" expr {
            $$ = CONCURRENT_CONTROL1($1, $3, $5, $7, @$); }
    | declaration_type_spec "::" id "=" expr ":" expr ":" expr {
            $$ = CONCURRENT_CONTROL2($1, $3, $5, $7, $9, @$); }
    ;

concurrent_locality_star
    : concurrent_locality_star concurrent_locality {
        $$ = $1; LIST_ADD($$, $2); }
    | %empty { LIST_NEW($$); }
    ;

concurrent_locality
    : KW_LOCAL "(" id_list ")" { $$ = CONCURRENT_LOCAL($3, @$); }
    | KW_LOCAL_INIT "(" id_list ")" { $$ = CONCURRENT_LOCAL_INIT($3, @$); }
    | KW_SHARED "(" id_list ")" { $$ = CONCURRENT_SHARED($3, @$); }
    | KW_DEFAULT "(" KW_NONE ")" { $$ = CONCURRENT_DEFAULT(@$); }
    | KW_REDUCE "(" reduce_op ":" id_list ")" {
        $$ = CONCURRENT_REDUCE($3, $5, @$); }
    ;

comma_opt
    : ","
    | %empty
    ;

forall_statement
    : KW_FORALL "(" concurrent_control_list ")"
        concurrent_locality_star sep statements endforall {
            $$ = FORALL1($3, $5, TRIVIA_AFTER($6, @$), $7, @$); }
    | KW_FORALL "(" concurrent_control_list "," expr ")"
        concurrent_locality_star sep statements endforall {
            $$ = FORALL2($3, $5, $7, TRIVIA_AFTER($8, @$), $9, @$); }
    ;

forall_statement_single
    : KW_FORALL "(" concurrent_control_list ")"
        assignment_statement { $$ = FORALLSINGLE1($3, $5, @$); }
    | KW_FORALL "(" concurrent_control_list "," expr ")"
        assignment_statement { $$ = FORALLSINGLE2($3, $5, $7, @$); }
    ;

format_statement
    : TK_FORMAT { $$ = FORMAT($1, @$); }
    ;

data_statement
    : KW_DATA data_set_list { $$ = DATASTMT($2, @$); }
    ;

form_team_statement
    : form_team "(" expr "," expr ")" { $$ = FORMTEAM1($3, $5, @$); }
    | form_team "(" expr "," expr sync_stat_list ")" {
            $$ = FORMTEAM2($3, $5, $6, @$); }
    ;

form_team
    : KW_FORM KW_TEAM
    | KW_FORM_TEAM
    ;

reduce_op
    : "+" { $$ = REDUCE_OP_TYPE_ADD(@$); }
    | "*" { $$ = REDUCE_OP_TYPE_MUL(@$); }
    | ".and." { $$ = reduce_opType::ReduceAND; }
    | ".or." { $$ = reduce_opType::ReduceOR; }
    | ".eqv." { $$ = reduce_opType::ReduceEQV; }
    | ".neqv." { $$ = reduce_opType::ReduceNEQV; }
    | id  { $$ = REDUCE_OP_TYPE_ID($1, @$); }
    ;

inout
    : KW_IN_OUT
    | KW_INOUT
    ;

enddo
    : KW_END_DO              { $$ = 0; }
    | TK_LABEL KW_END_DO     { $$ = $1; }
    | KW_ENDDO               { $$ = 0; WARN_ENDDO(@$); }
    | TK_LABEL KW_ENDDO      { $$ = $1; }
    ;

endforall
    : KW_END_FORALL
    | KW_ENDFORALL
    ;

endif
    : KW_END_IF { $$ = 0; }
    | TK_LABEL KW_END_IF { $$ = $1; }
    | KW_ENDIF { $$ = 0; WARN_ENDIF(@$); }
    | TK_LABEL KW_ENDIF { $$ = $1; WARN_ENDIF(@2); }
    ;

end_select_stmt
    : end_select { $$ = 0; }
    | TK_LABEL end_select { $$ = $1; }
    ;

endwhere
    : KW_END_WHERE
    | KW_ENDWHERE
    ;

exit_statement
    : KW_EXIT { $$ = EXIT(@$); }
    | KW_EXIT id { $$ = EXIT2($2, @$); }
    ;

return_statement
    : KW_RETURN { $$ = RETURN(@$); }
    | KW_RETURN expr { $$ = RETURN1($2, @$); }
    ;

cycle_statement
    : KW_CYCLE { $$ = CYCLE(@$); }
    | KW_CYCLE id { $$ = CYCLE2($2, @$); }
    ;

continue_statement
    : KW_CONTINUE { $$ = CONTINUE(@$); }
    ;

entry_statement
    : KW_ENTRY id sub_args { $$ = ENTRY1($2, $3, @$); }
    | KW_ENTRY id sub_args bind result_opt { $$ = ENTRY2($2, $3, $4, $5, @$); }
    | KW_ENTRY id sub_args result bind_opt { $$ = ENTRY3($2, $3, $4, $5, @$); }
    ;

stop_statement
    : KW_STOP { $$ = STOP(@$); }
    | KW_STOP expr { $$ = STOP1($2, @$); }
    | KW_STOP "," KW_QUIET "=" expr { $$ = STOP2($5, @$); }
    | KW_STOP expr "," KW_QUIET "=" expr { $$ = STOP3($2, $6, @$); }
    ;

pause_statement
    : KW_PAUSE { $$ = make_Pause_t(p.m_a, @$, 0, nullptr, nullptr); }
    | KW_PAUSE expr { $$ = make_Pause_t(p.m_a, @$, 0, EXPR($2), nullptr); }
    ;

error_stop_statement
    : KW_ERROR KW_STOP { $$ = ERROR_STOP(@$); }
    | KW_ERROR KW_STOP expr { $$ = ERROR_STOP1($3, @$); }
    | KW_ERROR KW_STOP "," KW_QUIET "=" expr { $$ = ERROR_STOP2($6, @$); }
    | KW_ERROR KW_STOP expr "," KW_QUIET "=" expr {
            $$ = ERROR_STOP3($3, $7, @$); }
    ;

event_post_statement
    : KW_EVENT KW_POST "(" expr ")" { $$ = EVENT_POST($4, @$); }
    | KW_EVENT KW_POST "(" expr "," event_post_stat_list ")" {
            $$ = EVENT_POST1($4, $6, @$); }
    ;

notify_wait_statement
    : KW_NOTIFY KW_WAIT "(" expr ")" {
            $$ = NOTIFY_WAIT($4, @$); }
    | KW_NOTIFY KW_WAIT "(" expr "," event_wait_spec_list ")" {
            $$ = NOTIFY_WAIT1($4, $6, @$); }
    ;

event_wait_statement
    : KW_EVENT KW_WAIT "(" expr ")" {
            $$ = EVENT_WAIT($4, @$); }
    | KW_EVENT KW_WAIT "(" expr "," event_wait_spec_list ")" {
            $$ = EVENT_WAIT1($4, $6, @$); }
    ;

sync_all_statement
    : sync_all { $$ = SYNC_ALL(@$); }
    | sync_all "(" ")" { $$ = SYNC_ALL1(@$); }
    | sync_all "(" sync_stat_list ")" { $$ = SYNC_ALL2($3, @$); }
    ;

sync_all
    : KW_SYNC KW_ALL
    | KW_SYNC_ALL
    ;

sync_images_statement
    : sync_images "(" "*" ")" { $$ = SYNC_IMAGE1(Asterisk, @$); }
    | sync_images "(" expr ")" { $$ = SYNC_IMAGE2($3, @$); }
    | sync_images "(" "*" sync_stat_list ")" {
            $$ = SYNC_IMAGE3(Asterisk, $4, @$); }
    | sync_images "(" expr sync_stat_list ")" { $$ = SYNC_IMAGE4($3, $4, @$); }
    ;

sync_images
    : KW_SYNC KW_IMAGES
    | KW_SYNC_IMAGES
    ;

sync_memory_statement
    : sync_memory { $$ = SYNC_MEMORY(@$); }
    | sync_memory "(" ")" { $$ = SYNC_MEMORY1(@$); }
    | sync_memory "(" sync_stat_list ")" { $$ = SYNC_MEMORY2($3, @$); }
    ;
sync_memory
    : KW_SYNC KW_MEMORY
    | KW_SYNC_MEMORY
    ;

sync_team_statement
    : sync_team "(" expr ")" { $$ = SYNCTEAM1($3, @$); }
    | sync_team "(" expr sync_stat_list ")" { $$ = SYNCTEAM2($3, $4, @$); }
    ;

sync_team
    : KW_SYNC KW_TEAM
    | KW_SYNC_TEAM
    ;

event_wait_spec_list
    : event_wait_spec_list "," event_wait_spec { $$ = $1; LIST_ADD($$, $3); }
    | event_wait_spec { LIST_NEW($$); LIST_ADD($$, $1); }
    | %empty { LIST_NEW($$); }
    ;

event_wait_spec
    : id "=" expr { $$ = EVENT_WAIT_KW_ARG($1, $3, @$); }
    ;

event_post_stat_list
    : event_post_stat_list "," sync_stat { $$ = $1; LIST_ADD($$, $3); }
    | sync_stat { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

sync_stat_list
    : sync_stat_list "," sync_stat { $$ = $1; LIST_ADD($$, $3); }
    | "," sync_stat { LIST_NEW($$); LIST_ADD($$, $2); }
    | sync_stat { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

sync_stat
    : KW_STAT "=" id { $$ = STAT($3, @$); }
    | KW_ERRMSG "=" id { $$ = ERRMSG($3, @$); }
    | KW_NEW_INDEX "=" expr { $$ = NEW_INDEX($3, @$); }
    ;

critical_statement
    : KW_CRITICAL sep statements end_critical {
            $$ = CRITICAL(TRIVIA_AFTER($2, @$), $3, @$); }
    | KW_CRITICAL "(" ")" sep statements end_critical {
            $$ = CRITICAL1(TRIVIA_AFTER($4, @$), $5, @$); }
    | KW_CRITICAL "(" sync_stat_list ")" sep statements end_critical {
            $$ = CRITICAL2($3, TRIVIA_AFTER($5, @$), $6, @$); }
    ;

change_team_statement
    : change_team "(" expr coarray_association_list ")"
        sep statements end_team_stmt {
            Vec<ast_t*> stmts = $7;
            append_labeled_end(p.m_a, stmts, $8, @8);
            $$ = CHANGETEAM1($3, $4, TRIVIA_AFTER($6, @$), stmts, @$); }
    | change_team "(" expr coarray_association_list ")"
        sep statements end_team_stmt "(" sync_stat_list ")" {
            Vec<ast_t*> stmts = $7;
            append_labeled_end(p.m_a, stmts, $8, @8);
            $$ = CHANGETEAM2($3, $4, TRIVIA_AFTER($6, @$), stmts, $10, @$); }
    | change_team "(" expr coarray_association_list sync_stat_list ")"
        sep statements end_team_stmt {
            Vec<ast_t*> stmts = $8;
            append_labeled_end(p.m_a, stmts, $9, @9);
            $$ = CHANGETEAM3($3, $4, $5, TRIVIA_AFTER($7, @$), stmts, @$); }
    | change_team "(" expr coarray_association_list sync_stat_list ")"
        sep statements end_team_stmt "(" sync_stat_list ")" {
            Vec<ast_t*> stmts = $8;
            append_labeled_end(p.m_a, stmts, $9, @9);
            $$ = CHANGETEAM4($3, $4, $5, TRIVIA_AFTER($7, @$), stmts, $11, @$); }
    ;

// A label on the END TEAM statement makes it a branch target inside the
// construct: it becomes a labeled CONTINUE at the end of the body, so a
// branch to it still executes END TEAM.
end_team_stmt
    : end_team { $$ = 0; }
    | TK_LABEL end_team { $$ = $1; }
    ;

coarray_association_list
    : coarray_association_list "," coarray_association { $$ = $1; LIST_ADD($$, $3); }
    | coarray_association { LIST_NEW($$); LIST_ADD($$, $1); }
    | %empty { LIST_NEW($$); }
    ;

coarray_association
    : id "[" coarray_arg_list "]" "=>" expr { $$ = COARRAY_ASSOC($1, $3, $6, @$); }
    ;

change_team
    : KW_CHANGE KW_TEAM
    | KW_CHANGE_TEAM
    ;

// -----------------------------------------------------------------------------
// Fortran expression

expr_list_opt
    : expr_list { $$ = $1; }
    | %empty { LIST_NEW($$); }
    ;

expr_list
    : expr_list "," expr { $$ = $1; LIST_ADD($$, $3); }
    | expr { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

rbracket
    : "]"
    | "/)"
    ;


designator
    : id { $$ = $1; }
    | struct_member_star id { NAME1($$, $2, $1, @$); }
    | id "(" fnarray_arg_list_opt ")" { $$ = FUNCCALLORARRAY($1, $3, @$); }
    | id "{" instantiate_symbol_list "}" "(" fnarray_arg_list_opt ")" { $$ = FUNCCALLORARRAY5($1, $6, $3, @$); }
    | TK_STRING "(" fnarray_arg_list_opt ")" { $$ = SUBSTRING($1, $3, @$);}
    | struct_member_star id "(" fnarray_arg_list_opt ")" {
            $$ = FUNCCALLORARRAY2($1, $2, $4, @$); }
    | id "(" fnarray_arg_list_opt ")" "(" fnarray_arg_list_opt ")" {
            $$ = FUNCCALLORARRAY3($1, $3, $6, @$); }
    | struct_member_star id "(" fnarray_arg_list_opt ")" "(" fnarray_arg_list_opt ")" {
            $$ = FUNCCALLORARRAY4($1, $2, $4, $7, @$); }
    | id "[" coarray_arg_list "]" {
            $$ = COARRAY1($1, $3, @$); }
    | struct_member_star id "[" coarray_arg_list "]" {
            $$ = COARRAY3($1, $2, $4, @$); }
    | id "(" fnarray_arg_list_opt ")" "[" coarray_arg_list "]" {
            $$ = COARRAY2($1, $3, $6, @$); }
    | struct_member_star id "(" fnarray_arg_list_opt ")" "[" coarray_arg_list "]" {
            $$ = COARRAY4($1, $2, $4, $7, @$); }
    ;
def_unary_operand
    : designator
    | TK_INTEGER        { $$ = INTEGER($1, @$); }
    | TK_REAL           { $$ = REAL($1, @$); }
    | TK_STRING         { $$ = STRING($1, @$); }
    | TK_BOZ_CONSTANT   { $$ = BOZ($1, @$); }
    | TK_HOLLERITH      { $$ = make_hollerith(p.m_a, @$, $1); }
    | ".true."          { $$ = TRUE($1, @$); }
    | ".false."         { $$ = FALSE($1, @$); }
    | "(" expr ")"      { $$ = PAREN($2, @$); }
    | "(" expr "?" cond_consequent ":" cond_expr_tail ")" { $$ = COND_EXPR($2, $4, $6, @$); }
    | "[" expr_list_opt rbracket { $$ = ARRAY_IN1($2, @$); }
    | "[" var_type "::" expr_list_opt rbracket { $$ = ARRAY_IN2($2, $4, @$); }
    | "[" id "::" expr_list_opt rbracket { $$ = ARRAY_IN3($2, $4, @$); }
    ;

// The type-spec of an array constructor, as an ArrayInitializer without
// values. `integer(ip)` and `t(4)` are both a var_type and an id with
// arguments; the GLR parses of the two merge here by %dprec, before `::`,
// instead of running in parallel over all the values of the constructor,
// which exhausts the parser for long constructors.
array_ctor_type_spec
    : var_type %dprec 2 {
            Vec<ast_t*> none; none.reserve(p.m_a, 0);
            $$ = ARRAY_IN2($1, none, @$); }
    | id %dprec 1 {
            Vec<ast_t*> none; none.reserve(p.m_a, 0);
            $$ = ARRAY_IN3($1, none, @$); }
    | id "(" fnarray_arg_list_opt ")" %dprec 1 {
            Vec<kind_item_t> kind = fnargs_to_kind_items(p.m_a, $3, p.diag);
            Vec<ast_t*> none; none.reserve(p.m_a, 0);
            $$ = ARRAY_IN4($1, ATTR_TYPE_NAME_KIND(Type, $1, kind, SPAN(@1, @4)),
                none, @$); }
    ;

expr
// ### primary
    : designator { $$ = $1; }
    | "[" expr_list_opt rbracket { $$ = ARRAY_IN1($2, @$); }
    | "[" array_ctor_type_spec "::" expr_list_opt rbracket {
            ArrayInitializer_t *spec = down_cast2<ArrayInitializer_t>($2);
            $$ = make_ArrayInitializer_t(p.m_a, @$, spec->m_vartype,
                spec->m_classtype, EXPRS($4), $4.size()); }
    | TK_INTEGER { $$ = INTEGER($1, @$); }
    | TK_REAL { $$ = REAL($1, @$); }
    | TK_STRING { $$ = STRING($1, @$); }
    | TK_BOZ_CONSTANT { $$ = BOZ($1, @$); }
    | TK_HOLLERITH { $$ = make_hollerith(p.m_a, @$, $1); }
    | ".true."  { $$ = TRUE($1, @$); }
    | ".false." { $$ = FALSE($1, @$); }
    | "(" expr ")" { $$ = PAREN($2, @$); }
    | "(" expr "?" cond_consequent ":" cond_expr_tail ")" { $$ = COND_EXPR($2, $4, $6, @$); }
    | "(" expr "," expr ")" { $$ = COMPLEX($2, $4, @$); }
    | "(" expr "," id "=" expr "," expr ")" {
            $$ = IMPLIED_DO_LOOP1($2, $4, $6, $8, @$); }
    | "(" expr "," expr "," id "=" expr "," expr ")" {
            $$ = IMPLIED_DO_LOOP2($2, $4, $6, $8, $10, @$); }
    | "(" expr "," expr "," expr_list "," id "=" expr "," expr ")" {
            $$ = IMPLIED_DO_LOOP3($2, $4, $6, $8, $10, $12, @$); }
    | "(" expr "," id "=" expr "," expr "," expr ")" {
            $$ = IMPLIED_DO_LOOP4($2, $4, $6, $8, $10, @$); }
    | "(" expr "," expr "," id "=" expr "," expr "," expr ")" {
            $$ = IMPLIED_DO_LOOP5($2, $4, $6, $8, $10, $12, @$); }
    | "(" expr "," expr "," expr_list "," id "=" expr "," expr "," expr ")" {
            $$ = IMPLIED_DO_LOOP6($2, $4, $6, $8, $10, $12, $14, @$); }
    | "(" expr "," id ":=" expr "," expr ")" {
            $$ = implied_do1(p.m_a, @$, $2, $4, $6, $8, nullptr, true); }
    | "(" expr "," expr "," id ":=" expr "," expr ")" {
            $$ = implied_do2(p.m_a, @$, $2, $4, $6, $8, $10, nullptr, true); }
    | "(" expr "," expr "," expr_list "," id ":=" expr "," expr ")" {
            $$ = implied_do3(p.m_a, @$, $2, $4, $6, $8, $10, $12, nullptr, true); }
    | "(" expr "," id ":=" expr "," expr "," expr ")" {
            $$ = implied_do1(p.m_a, @$, $2, $4, $6, $8, $10, true); }
    | "(" expr "," expr "," id ":=" expr "," expr "," expr ")" {
            $$ = implied_do2(p.m_a, @$, $2, $4, $6, $8, $10, $12, true); }
    | "(" expr "," expr "," expr_list "," id ":=" expr "," expr "," expr ")" {
            $$ = implied_do3(p.m_a, @$, $2, $4, $6, $8, $10, $12, $14, true); }

// ### level-1
    | TK_DEF_OP def_unary_operand { $$ = UNARY_DEFOP($1, $2, @$); }

// ### level-2
    | expr "+" expr { $$ = ADD($1, $3, @$); }
    | expr "-" expr { $$ = SUB($1, $3, @$); }
    | expr "*" expr { $$ = MUL($1, $3, @$); }
    | expr "/" expr { $$ = DIV($1, $3, @$); }
    | "-" expr %prec UMINUS { $$ = UNARY_MINUS($2, @$); }
    | "+" expr %prec UMINUS { $$ = UNARY_PLUS ($2, @$); }
    | expr "**" expr { $$ = POW($1, $3, @$); }

// ### level-3
    | expr "//" expr { $$ = STRCONCAT($1, $3, @$); }

// ### level-4
    | expr "==" expr { $$ = EQ($1, $3, @$); }
    | expr "/=" expr { $$ = NE($1, $3, @$); }
    | expr "<" expr { $$ = LT($1, $3, @$); }
    | expr "<=" expr { $$ = LE($1, $3, @$); }
    | expr ">" expr { $$ = GT($1, $3, @$); }
    | expr ">=" expr { $$ = GE($1, $3, @$); }

// ### level-5
    | ".not." expr { $$ = NOT($2, @$); }
    | expr ".and." expr { $$ = AND($1, $3, @$); }
    | expr ".or." expr { $$ = OR($1, $3, @$); }
    | expr ".xor." expr { $$ = XOR($1, $3, @$); }
    | expr ".eqv." expr { $$ = EQV($1, $3, @$); }
    | expr ".neqv." expr { $$ = NEQV($1, $3, @$); }
    | expr TK_DEF_OP expr { $$ = DEFOP($1, $2, $3, @$); }
    ;

cond_expr_tail
    : cond_consequent { $$ = $1; }
    | expr "?" cond_consequent ":" cond_expr_tail { $$ = COND_EXPR($1, $3, $5, @$); }
    ;

cond_consequent
    : expr { $$ = $1; }
    | ".nil." { $$ = NIL(@$); }
    ;

struct_member_star
    : struct_member_star struct_member { $$ = $1; PLIST_ADD($$, $2); }
    | struct_member { LIST_NEW($$); PLIST_ADD($$, $1); }
    ;

struct_member
    : id "%" { STRUCT_MEMBER1($$, $1); }
    | id "(" fnarray_arg_list_opt ")" "%" { STRUCT_MEMBER2($$, $1, $3); }
    | id "[" coarray_arg_list "]" "%" {
            $$ = coindexed_struct_member(p.m_a, $1, empty1(), $3); }
    | id "(" fnarray_arg_list_opt ")" "[" coarray_arg_list "]" "%" {
            $$ = coindexed_struct_member(p.m_a, $1, $3, $6); }
    ;

fnarray_arg_list_opt
    : fnarray_arg_list_opt "," fnarray_arg { $$ = $1; PLIST_ADD($$, $3); }
    | fnarray_arg { LIST_NEW($$); PLIST_ADD($$, $1); }
    | %empty { LIST_NEW($$); }
    ;

fnarray_arg
    : expr                   { $$ = ARRAY_COMP_DECL_0i0($1, @$); }
    | ":"                    { $$ = ARRAY_COMP_DECL_001(@$); }
    | expr ":"               { $$ = ARRAY_COMP_DECL_a01($1, @$); }
    | ":" expr               { $$ = ARRAY_COMP_DECL_0b1($2, @$); }
    | expr ":" expr          { $$ = ARRAY_COMP_DECL_ab1($1, $3, @$); }
    | "::" expr              { $$ = ARRAY_COMP_DECL_00c($2, @$); }
    | ":" ":" expr           { $$ = ARRAY_COMP_DECL_00c($3, @$); }
    | expr "::" expr         { $$ = ARRAY_COMP_DECL_a0c($1, $3, @$); }
    | expr ":" ":" expr      { $$ = ARRAY_COMP_DECL_a0c($1, $4, @$); }
    | ":" expr ":" expr      { $$ = ARRAY_COMP_DECL_0bc($2, $4, @$); }
    | expr ":" expr ":" expr { $$ = ARRAY_COMP_DECL_abc($1, $3, $5, @$); }
    | id "=" expr            { $$ = ARRAY_COMP_DECL1k($1, $3, @$); }
    | "*" TK_INTEGER         { $$ = ARRAY_COMP_DECL_label($2, @$); }
    ;

coarray_arg_list
    : coarray_arg_list "," coarray_arg { $$ = $1; PLIST_ADD($$, $3); }
    | coarray_arg { LIST_NEW($$); PLIST_ADD($$, $1); }
    ;

coarray_arg
    : expr                   { $$ = COARRAY_COMP_DECL_0i0($1, @$); }
    | ":"                    { $$ = COARRAY_COMP_DECL_001(@$); }
    | expr ":"               { $$ = COARRAY_COMP_DECL_a01($1, @$); }
    | ":" expr               { $$ = COARRAY_COMP_DECL_0b1($2, @$); }
    | expr ":" expr          { $$ = COARRAY_COMP_DECL_ab1($1, $3, @$); }
    | id "=" expr            { $$ = COARRAY_COMP_DECL1k($1, $3, @$); }
    | "*"                    { $$ = COARRAY_COMP_DECL_star(@$); }
    | expr ":" "*"           { $$ = COARRAY_COMP_DECL_astar($1, @$); }
    ;

id_list_opt
    : id_list
    | %empty { LIST_NEW($$); }
    ;

id_list
    : id_list "," id { $$ = $1; LIST_ADD($$, $3); }
    | id { LIST_NEW($$); LIST_ADD($$, $1); }
    ;

id_opt
    : id { $$ = $1; }
    | %empty { $$ = nullptr; }
    ;


id
    : TK_NAME { $$ = SYMBOL($1, @$); }
    | KW_ABSTRACT { $$ = SYMBOL($1, @$); }
    | KW_ALL { $$ = SYMBOL($1, @$); }
    | KW_ALLOCATABLE { $$ = SYMBOL($1, @$); }
    | KW_ALLOCATE { $$ = SYMBOL($1, @$); }
    | KW_ASSIGN { $$ = SYMBOL($1, @$); }
    | KW_ASSIGNMENT { $$ = SYMBOL($1, @$); }
    | KW_ASSOCIATE { $$ = SYMBOL($1, @$); }
    | KW_ASYNCHRONOUS { $$ = SYMBOL($1, @$); }
    | KW_BACKSPACE { $$ = SYMBOL($1, @$); }
    | KW_BIND { $$ = SYMBOL($1, @$); }
    | KW_BLOCK { $$ = SYMBOL($1, @$); }
    | KW_BYTE { $$ = SYMBOL($1, @$); }
    | KW_CALL { $$ = SYMBOL($1, @$); }
    | KW_CASE { $$ = SYMBOL($1, @$); }
    | KW_CHANGE { $$ = SYMBOL($1, @$); }
    | KW_CHARACTER { $$ = SYMBOL($1, @$); }
    | KW_CLASS { $$ = SYMBOL($1, @$); }
    | KW_CLOSE { $$ = SYMBOL($1, @$); }
    | KW_CODIMENSION { $$ = SYMBOL($1, @$); }
    | KW_COMMON { $$ = SYMBOL($1, @$); }
    | KW_COMPLEX { $$ = SYMBOL($1, @$); }
    | KW_CONCURRENT { $$ = SYMBOL($1, @$); }
    | KW_CONTAINS { $$ = SYMBOL($1, @$); }
    | KW_CONTIGUOUS { $$ = SYMBOL($1, @$); }
    | KW_CONTINUE { $$ = SYMBOL($1, @$); }
    | KW_CRITICAL { $$ = SYMBOL($1, @$); }
    | KW_CYCLE { $$ = SYMBOL($1, @$); }
    | KW_DATA { $$ = SYMBOL($1, @$); }
    | KW_DEALLOCATE { $$ = SYMBOL($1, @$); }
    | KW_DEFAULT { $$ = SYMBOL($1, @$); }
    | KW_DEFERRED { $$ = SYMBOL($1, @$); }
    | KW_DIMENSION { $$ = SYMBOL($1, @$); }
    | KW_DO { $$ = SYMBOL($1, @$); }
    | KW_DOWHILE { $$ = SYMBOL($1, @$); }
    | KW_DOUBLE { $$ = SYMBOL($1, @$); }
    | KW_DOUBLE_PRECISION { $$ = SYMBOL($1, @$); }
    | KW_DOUBLE_COMPLEX { $$ = SYMBOL($1, @$); }
    | KW_ELEMENTAL { $$ = SYMBOL($1, @$); }
    | KW_ELSE { $$ = SYMBOL($1, @$); }
    | KW_ELSEIF { $$ = SYMBOL($1, @$); }
    | KW_ELSEWHERE { $$ = SYMBOL($1, @$); }
    | KW_END { $$ = SYMBOL($1, @$); }
    | KW_ENDDO { $$ = SYMBOL($1, @$); }
    | KW_ENDIF { $$ = SYMBOL($1, @$); }
    | KW_ENDINTERFACE { $$ = SYMBOL($1, @$); }
    | KW_ENDTYPE { $$ = SYMBOL($1, @$); }
    | KW_ENDPROGRAM { $$ = SYMBOL($1, @$); }
    | KW_ENDMODULE { $$ = SYMBOL($1, @$); }
    | KW_ENDSUBMODULE { $$ = SYMBOL($1, @$); }
    | KW_ENDBLOCK { $$ = SYMBOL($1, @$); }
    | KW_ENDBLOCKDATA { $$ = SYMBOL($1, @$); }
    | KW_ENDSUBROUTINE { $$ = SYMBOL($1, @$); }
    | KW_ENDFUNCTION { $$ = SYMBOL($1, @$); }
    | KW_ENDPROCEDURE { $$ = SYMBOL($1, @$); }
    | KW_ENDENUM { $$ = SYMBOL($1, @$); }
    | KW_ENDSELECT { $$ = SYMBOL($1, @$); }
    | KW_ENDASSOCIATE { $$ = SYMBOL($1, @$); }
    | KW_ENDFORALL { $$ = SYMBOL($1, @$); }
    | KW_ENDWHERE { $$ = SYMBOL($1, @$); }
    | KW_ENDCRITICAL { $$ = SYMBOL($1, @$); }
    | KW_ENDFILE { $$ = SYMBOL($1, @$); }
    | KW_ENTRY { $$ = SYMBOL($1, @$); }
    | KW_ENUM { $$ = SYMBOL($1, @$); }
    | KW_ENUMERATOR { $$ = SYMBOL($1, @$); }
    | KW_EQUIVALENCE { $$ = SYMBOL($1, @$); }
    | KW_ERRMSG { $$ = SYMBOL($1, @$); }
    | KW_ERROR { $$ = SYMBOL($1, @$); }
    | KW_EVENT { $$ = SYMBOL($1, @$); }
    | KW_NOTIFY { $$ = SYMBOL($1, @$); }
    | KW_EXIT { $$ = SYMBOL($1, @$); }
    | KW_EXTENDS { $$ = SYMBOL($1, @$); }
    | KW_EXTENSIBLE { $$ = SYMBOL($1, @$); }
    | KW_EXTERNAL { $$ = SYMBOL($1, @$); }
    | KW_FILE { $$ = SYMBOL($1, @$); }
    | KW_FINAL { $$ = SYMBOL($1, @$); }
    | KW_FLUSH { $$ = SYMBOL($1, @$); }
    | KW_FORALL { $$ = SYMBOL($1, @$); }
    | KW_FORMATTED { $$ = SYMBOL($1, @$); }
    | KW_FORM { $$ = SYMBOL($1, @$); }
    | KW_FORM_TEAM { $$ = SYMBOL($1, @$); }
    | KW_FUNCTION { $$ = SYMBOL($1, @$); }
    | KW_GENERIC { $$ = SYMBOL($1, @$); }
    | KW_GO { $$ = SYMBOL($1, @$); }
    | KW_GOTO { $$ = SYMBOL($1, @$); }
    | KW_IF { $$ = SYMBOL($1, @$); }
    | KW_IMAGES { $$ = SYMBOL($1, @$); }
    | KW_IMPLICIT { $$ = SYMBOL($1, @$); }
    | KW_IMPORT { $$ = SYMBOL($1, @$); }
    | KW_IMPURE { $$ = SYMBOL($1, @$); }
    | KW_IN { $$ = SYMBOL($1, @$); }
    | KW_INCLUDE { $$ = SYMBOL($1, @$); }
    | KW_INOUT { $$ = SYMBOL($1, @$); }
    | KW_INQUIRE { $$ = SYMBOL($1, @$); }
    | KW_INSTANTIATE { $$ = SYMBOL($1, @$); }
    | KW_INTEGER { $$ = SYMBOL($1, @$); }
    | KW_INTENT { $$ = SYMBOL($1, @$); }
    | KW_INTERFACE { $$ = SYMBOL($1, @$); }
    | KW_INTRINSIC { $$ = SYMBOL($1, @$); }
    | KW_IS { $$ = SYMBOL($1, @$); }
    | KW_KIND { $$ = SYMBOL($1, @$); }
    | KW_LEN { $$ = SYMBOL($1, @$); }
    | KW_LOCAL { $$ = SYMBOL($1, @$); }
    | KW_LOCAL_INIT { $$ = SYMBOL($1, @$); }
    | KW_LOGICAL { $$ = SYMBOL($1, @$); }
    | KW_MEMORY { $$ = SYMBOL($1, @$); }
    | KW_MODULE { $$ = SYMBOL($1, @$); }
    | KW_MOLD { $$ = SYMBOL($1, @$); }
    | KW_NAME { $$ = SYMBOL($1, @$); }
    | KW_NAMELIST { $$ = SYMBOL($1, @$); }
    | KW_NEW_INDEX { $$ = SYMBOL($1, @$); }
    | KW_NOPASS { $$ = SYMBOL($1, @$); }
    | KW_NON_INTRINSIC { $$ = SYMBOL($1, @$); }
    | KW_NON_OVERRIDABLE { $$ = SYMBOL($1, @$); }
    | KW_NON_RECURSIVE { $$ = SYMBOL($1, @$); }
    | KW_NONE { $$ = SYMBOL($1, @$); }
    | KW_NULLIFY { $$ = SYMBOL($1, @$); }
    | KW_ONLY { $$ = SYMBOL($1, @$); }
    | KW_OPEN { $$ = SYMBOL($1, @$); }
    | KW_OPERATOR { $$ = SYMBOL($1, @$); }
    | KW_OPTIONAL { $$ = SYMBOL($1, @$); }
    | KW_OUT { $$ = SYMBOL($1, @$); }
    | KW_PARAMETER { $$ = SYMBOL($1, @$); }
    | KW_PASS { $$ = SYMBOL($1, @$); }
    | KW_PAUSE { $$ = SYMBOL($1, @$); }
    | KW_POINTER { $$ = SYMBOL($1, @$); }
    | KW_POST { $$ = SYMBOL($1, @$); }
    | KW_PRECISION { $$ = SYMBOL($1, @$); }
    | KW_PRINT { $$ = SYMBOL($1, @$); }
    | KW_PRIVATE { $$ = SYMBOL($1, @$); }
    | KW_PROCEDURE { $$ = SYMBOL($1, @$); }
    | KW_PROGRAM { $$ = SYMBOL($1, @$); }
    | KW_PROTECTED { $$ = SYMBOL($1, @$); }
    | KW_PUBLIC { $$ = SYMBOL($1, @$); }
    | KW_PURE { $$ = SYMBOL($1, @$); }
    | KW_QUIET { $$ = SYMBOL($1, @$); }
    | KW_RANK { $$ = SYMBOL($1, @$); }
    | KW_READ { $$ = SYMBOL($1, @$); }
    | KW_REAL { $$ = SYMBOL($1, @$); }
    | KW_RECURSIVE { $$ = SYMBOL($1, @$); }
    | KW_REDUCE { $$ = SYMBOL($1, @$); }
    | KW_REQUIREMENT { $$ = SYMBOL($1, @$); }
    | KW_REQUIRE { $$ = SYMBOL($1, @$); }
    | KW_RESULT { $$ = SYMBOL($1, @$); }
    | KW_RETURN { $$ = SYMBOL($1, @$); }
    | KW_REWIND { $$ = SYMBOL($1, @$); }
    | KW_SAVE { $$ = SYMBOL($1, @$); }
    | KW_SELECT { $$ = SYMBOL($1, @$); }
    | KW_SELECT_CASE { $$ = SYMBOL($1, @$); }
    | KW_SELECT_RANK { $$ = SYMBOL($1, @$); }
    | KW_SELECT_TYPE { $$ = SYMBOL($1, @$); }
    | KW_SEQUENCE { $$ = SYMBOL($1, @$); }
    | KW_SHARED { $$ = SYMBOL($1, @$); }
    | KW_SOURCE { $$ = SYMBOL($1, @$); }
    | KW_STAT { $$ = SYMBOL($1, @$); }
    | KW_STOP { $$ = SYMBOL($1, @$); }
    | KW_SUBMODULE { $$ = SYMBOL($1, @$); }
    | KW_SUBROUTINE { $$ = SYMBOL($1, @$); }
    | KW_SYNC { $$ = SYMBOL($1, @$); }
    | KW_TARGET { $$ = SYMBOL($1, @$); }
    | KW_TEAM { $$ = SYMBOL($1, @$); }
    | KW_TEAM_NUMBER { $$ = SYMBOL($1, @$); }
    | KW_TEMPLATE { $$ = SYMBOL($1, @$); }
    | KW_THEN { $$ = SYMBOL($1, @$); }
    | KW_TO { $$ = SYMBOL($1, @$); }
    | KW_TYPE { $$ = SYMBOL($1, @$); }
    | KW_UNFORMATTED { $$ = SYMBOL($1, @$); }
    | KW_USE { $$ = SYMBOL($1, @$); }
    | KW_VALUE { $$ = SYMBOL($1, @$); }
    | KW_VOLATILE { $$ = SYMBOL($1, @$); }
    | KW_WAIT { $$ = SYMBOL($1, @$); }
    | KW_WHERE { $$ = SYMBOL($1, @$); }
    | KW_WHILE { $$ = SYMBOL($1, @$); }
    | KW_WRITE { $$ = SYMBOL($1, @$); }
    | KW_LIST { $$ = SYMBOL($1, @$); }
    | KW_SET { $$ = SYMBOL($1, @$); }
    | KW_DICT { $$ = SYMBOL($1, @$); }
    | KW_TUPLE { $$ = SYMBOL($1, @$); }
    ;
