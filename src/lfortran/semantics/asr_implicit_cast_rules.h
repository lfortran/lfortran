#ifndef LFORTRAN_SEMANTICS_ASR_IMPLICIT_CAST_RULES_H
#define LFORTRAN_SEMANTICS_ASR_IMPLICIT_CAST_RULES_H

#include <libasr/asr.h>
#include <lfortran/ast.h>
#include <lfortran/semantics/semantic_exception.h>
#include <libasr/asr_utils.h>


#define num_types 7

using LCompilers::diag::Level;
using LCompilers::diag::Stage;
using LCompilers::diag::Label;
using LCompilers::diag::Diagnostic;
namespace LCompilers::LFortran {
class ImplicitCastRules {
private:
  //! Default case when no conversion is needed.
  static const int no_cast_required = -1;
  //! Error case when conversion is not possible or is illegal.
  static const int error_case = -2;
  static const int integer_to_real = ASR::cast_kindType::IntegerToReal;
  static const int integer_to_integer = ASR::cast_kindType::IntegerToInteger;
  static const int integer_to_unsigned_integer = ASR::cast_kindType::IntegerToUnsignedInteger;
  static const int real_to_integer = ASR::cast_kindType::RealToInteger;
  static const int real_to_complex = ASR::cast_kindType::RealToComplex;
  static const int integer_to_complex = ASR::cast_kindType::IntegerToComplex;
  static const int integer_to_logical = ASR::cast_kindType::IntegerToLogical;
  static const int complex_to_complex = ASR::cast_kindType::ComplexToComplex;
  static const int complex_to_real = ASR::cast_kindType::ComplexToReal;
  static const int real_to_real = ASR::cast_kindType::RealToReal;
  static const int complex_to_integer = ASR::cast_kindType::ComplexToInteger;
  static const int logical_to_integer = ASR::cast_kindType::LogicalToInteger;
  static const int logical_to_real = ASR::cast_kindType::LogicalToReal;
  static const int logical_to_logical = ASR::cast_kindType::LogicalToLogical;
  static const int string_to_string = ASR::cast_kindType::StringToString;

  //! Stores the variable part of error messages to be passed to SemanticError.
  static constexpr const char *type_names[num_types][2] = {
      {"Integer", "Integer Pointer"},
      {"UnsignedInteger", "Unsigned Integer Pointer"},
      {"Real", "Integer or Real or Real Pointer"},
      {"Complex", "Integer, Real or Complex or Complex Pointer"},
      {"String", "String Pointer"},
      {"Logical", "Integer or Logical Pointer"},
      {"Derived", "Derived Pointer"}
  };

  /*
   * Rule map for performing implicit cast represented by a 2D integer array.
   *
   * Key is the pair of indices with row index denoting the source type
   * and column index denoting the destination type.
   */
  static constexpr const int rule_map[num_types][num_types] = {

      // Integer
      {integer_to_integer, integer_to_unsigned_integer, integer_to_real, integer_to_complex,
       error_case, integer_to_logical, error_case},

      // Unsigned Integer
      {error_case, error_case, error_case, error_case,
       error_case, error_case, error_case},

      // Real
      {real_to_integer, error_case, real_to_real, real_to_complex,
       no_cast_required, no_cast_required, no_cast_required},

      // Complex
      {complex_to_integer, error_case, complex_to_real, complex_to_complex,
       no_cast_required, no_cast_required, no_cast_required},

      // String
      {no_cast_required, no_cast_required, no_cast_required, no_cast_required,
       string_to_string, no_cast_required, no_cast_required},

      // Logical
      {logical_to_integer, no_cast_required, no_cast_required, no_cast_required,
       no_cast_required, logical_to_logical, no_cast_required},

      // Derived
      {no_cast_required, no_cast_required, no_cast_required, no_cast_required,
       no_cast_required, no_cast_required, no_cast_required},
  };

  /*
   * Priority of different types to be used in conversion
   * when source and destination are directly not deducible.
   */
  static constexpr const int type_priority[num_types] = {
      4,  // Integer
      -1,  // Unsigned Integer
      5,  // Real
      6,  // Complex
      -1, // String
      -1, // Logical
      -1  // Derived
  };

public:
  // Whether a cast of the constant array `value` to `dest_type` involves a
  // real(10), real(16) or complex(16) element, which the casts of the raw
  // data of an array constant do not handle.
  static bool is_extended_array_cast(ASR::expr_t *value, ASR::ttype_t *dest_type) {
      ASR::ttype_t *src_elem = ASRUtils::extract_type(ASRUtils::expr_type(value));
      ASR::ttype_t *dst_elem = ASRUtils::extract_type(dest_type);
      bool src_i16 = ASR::is_a<ASR::Integer_t>(*src_elem)
          && ASRUtils::extract_kind_from_ttype_t(src_elem) == 16;
      bool dst_i16 = ASR::is_a<ASR::Integer_t>(*dst_elem)
          && ASRUtils::extract_kind_from_ttype_t(dst_elem) == 16;
      return src_i16 || dst_i16
          || ASRUtils::is_extended_real_or_complex(ASRUtils::expr_type(value))
          || ASRUtils::is_extended_real_or_complex(dest_type);
  }

  // Whether the cast of a constant array to elements of type `dest_type` is
  // folded by element: `set_converted_value` has no loop over the raw data
  // for it.
  static bool is_array_cast_by_element(ASR::cast_kindType cast_kind,
          ASR::ttype_t *dest_type) {
      int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type);
      return cast_kind == ASR::cast_kindType::ComplexToReal
          || cast_kind == ASR::cast_kindType::ComplexToInteger
          || (cast_kind == ASR::cast_kindType::RealToInteger
              && (dest_kind == 1 || dest_kind == 2));
  }

  // Truncates `v` to an integer, without a loss of precision. Returns false
  // if the result is not in the int64_t range, or `v` is NaN.
  static bool real16_to_int64(lf_float128 v, int64_t &out) {
      return ASRUtils::real16_integral_to_int64(_lfortran_f128_signbit(v)
          ? _lfortran_f128_ceiling(v) : _lfortran_f128_floor(v), out);
  }

  // `v` truncated to an integer; a value out of range is converted as double
  static int64_t truncate_real16(lf_float128 v) {
      int64_t i = 0;
      return real16_to_int64(v, i) ? i
          : static_cast<int64_t>(_lfortran_f128_to_double(v));
  }

  enum class Representable { Yes, No, NaN };

  // Whether the real or complex constant `value`, truncated to an integer, is
  // a value of the integer type `dest_type`. Infinities are not.
  // The conversion to integer(16) saturates, as when the program runs, and
  // conversions between other types always give a value.
  static Representable is_representable(ASR::expr_t *value, ASR::ttype_t *dest_type) {
      int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type);
      if (!ASR::is_a<ASR::Integer_t>(*dest_type) || dest_kind == 16) {
          return Representable::Yes;
      }
      int64_t i = 0;
      bool is_nan = false, in_range = false;
      auto convert_r16 = [&](lf_float128 v) {
          double d = _lfortran_f128_to_double(v);
          is_nan = d != d;
          in_range = real16_to_int64(v, i);
      };
      auto convert = [&](long double v) {
          is_nan = v != v;
          in_range = ASRUtils::real10_integral_to_int64(v, i);
      };
      if (ASR::is_a<ASR::RealConstant_t>(*value)) {
          ASR::RealConstant_t *r = ASR::down_cast<ASR::RealConstant_t>(value);
          int kind = ASRUtils::extract_kind_from_ttype_t(r->m_type);
          if (kind == 16) {
              convert_r16(ASRUtils::real_constant_get_r16(r));
          } else {
              convert(kind == 10 ? ASRUtils::real_constant_get_r10(r) : r->m_r);
          }
      } else if (ASR::is_a<ASR::ComplexConstant_t>(*value)) {
          ASR::ComplexConstant_t *c = ASR::down_cast<ASR::ComplexConstant_t>(value);
          if (ASRUtils::complex_constant_is_r16(c)) {
              convert_r16(ASRUtils::complex_constant_re_r16(c));
          } else {
              convert(ASRUtils::complex_constant_re(c));
          }
      } else {
          return Representable::Yes;
      }
      if (is_nan) {
          return Representable::NaN;
      }
      return in_range && ASRUtils::int64_fits_integer_kind(i, dest_kind)
          ? Representable::Yes : Representable::No;
  }

  // Whether `expr` is the conversion of a constant array that was not folded
  // because an element is out of the range of the destination type. NaN is
  // accepted; it is converted when the program runs.
  static bool is_overflowing_array_cast(Allocator &al, ASR::expr_t *expr) {
      if (!ASR::is_a<ASR::Cast_t>(*expr) || ASRUtils::expr_value(expr) != nullptr) {
          return false;
      }
      ASR::expr_t *arg = ASRUtils::expr_value(ASR::down_cast<ASR::Cast_t>(expr)->m_arg);
      ASR::ttype_t *dest_type = ASRUtils::extract_type(ASRUtils::expr_type(expr));
      if (arg == nullptr || !ASR::is_a<ASR::ArrayConstant_t>(*arg)
              || !ASRUtils::is_array_constant_element_type(dest_type)) {
          return false;
      }
      ASR::ArrayConstant_t *array = ASR::down_cast<ASR::ArrayConstant_t>(arg);
      int64_t n = ASRUtils::get_fixed_size_of_array(array->m_type);
      for (int64_t i = 0; i < n; i++) {
          if (is_representable(ASRUtils::fetch_ArrayConstant_value(al, array, i),
                  dest_type) == Representable::No) {
              return true;
          }
      }
      return false;
  }

  // The constant array `array` converted to the element type `dest_type`, by
  // converting each of its elements, or nullptr if an element does not fold
  // or is not representable in `dest_type`, or an array constant cannot hold
  // `dest_type` (complex(10)).
  static ASR::expr_t* fold_array_cast_by_element(Allocator &al,
          const Location &a_loc, ASR::ArrayConstant_t *array,
          ASR::ttype_t *dest_type, diag::Diagnostics &diag) {
      if (!ASRUtils::is_array_constant_element_type(
              ASRUtils::extract_type(dest_type))) {
          return nullptr;
      }
      size_t array_size = ASRUtils::get_fixed_size_of_array(array->m_type);
      Vec<ASR::expr_t*> elements; elements.reserve(al, array_size);
      for (size_t i = 0; i < array_size; i++) {
          ASR::expr_t *element = ASRUtils::fetch_ArrayConstant_value(al, array, i);
          if (is_representable(element, dest_type) != Representable::Yes) {
              return nullptr;
          }
          set_converted_value(al, a_loc, &element, ASRUtils::expr_type(element),
              dest_type, diag);
          if (ASRUtils::expr_value(element) == nullptr) {
              return nullptr;
          }
          elements.push_back(al, element);
      }
      ASR::Array_t *array_type = ASR::down_cast<ASR::Array_t>(array->m_type);
      void *new_data = ASRUtils::set_ArrayConstant_data(elements.p, array_size, dest_type);
      ASR::ttype_t *new_array_type = ASRUtils::TYPE(ASR::make_Array_t(al,
          dest_type->base.loc, dest_type, array_type->m_dims, array_type->n_dims,
          ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
      return ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(al, array->base.base.loc,
          new_data, new_array_type, array->m_storage_format));
  }

  /*
   * Adds ImplicitCast node if necessary.
   *
   * @param al Allocator&
   * @param a_loc Location&
   * @param convert_can ASR::expr_t** Address of the pointer to
   *                                 conversion candidate.
   * @param source_type ASR::ttype_t* Source type.
   * @param dest_type AST::ttype_t* Destination type.
   */
  static void set_converted_value(Allocator &al, const Location &a_loc,
                                  ASR::expr_t **convert_can,
                                  ASR::ttype_t *source_type,
                                  ASR::ttype_t *dest_type, diag::Diagnostics &diag) {
      if ((ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(source_type))
           || ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(dest_type)))) {
          // No casting supported currently for `StructType`
          return;
      }

      if (ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(source_type))
          && ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(dest_type))) {
          // FunctionType-to-FunctionType reconciliation is handled in
          // Call_t_body for call arguments.  Do not insert a cast here
          // because structural comparison of polymorphic class arguments
          // can give false negatives (anonymous struct vs named class type),
          // leading to spurious casts and LLVM type mismatches.
          return;
      }

      if ((ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(source_type))
           || ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(dest_type)))) {
          return;
      }
      if (ASRUtils::types_equal(source_type, dest_type, nullptr, nullptr, true)) {
          return;
      }

    // Allocatable is a wrapper, like Pointer. The cast kind comes from the
    // element types; an allocatable integer array is still an integer array.
    ASR::ttype_t *source_type2 = ASRUtils::extract_type(source_type);
    ASR::ttype_t *dest_type2 = ASRUtils::extract_type(dest_type);
    if (source_type2->type >= num_types || dest_type2->type >= num_types) {
      // No implicit cast rules exist for non-intrinsic types (e.g., StructType,
      // FunctionType, CPtr, EnumType, UnionType, TypeParameter).
      return;
    }
    if (source_type2->type == dest_type2->type ||
        ASRUtils::is_same_type_pointer(source_type, dest_type)) {
      int source_kind = ASRUtils::extract_kind_from_ttype_t(source_type2);
      int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
      if (source_kind == dest_kind) {
        return;
      }
    }

    LCOMPILERS_ASSERT(source_type2->type < num_types);
    LCOMPILERS_ASSERT(dest_type2->type < num_types);
    int cast_kind = rule_map[source_type2->type][dest_type2->type];
    if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::RealToComplex) {
        // The real is first converted to the kind of the complex parts, so
        // that the backend only builds the complex from parts of its kind.
        int src_part_kind = ASRUtils::extract_kind_from_ttype_t(source_type2);
        int dest_part_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
        if (src_part_kind != dest_part_kind &&
                (src_part_kind == 10 || dest_part_kind == 10)) {
            ASR::ttype_t *part_type = ASRUtils::TYPE(ASR::make_Real_t(al,
                dest_type2->base.loc, dest_part_kind));
            if (ASRUtils::is_array(source_type)) {
                ASR::dimension_t* m_dims = nullptr;
                size_t n_dims = ASRUtils::extract_dimensions_from_ttype(source_type, m_dims);
                part_type = ASRUtils::make_Array_t_util(al, source_type->base.loc,
                    part_type, m_dims, n_dims);
            }
            set_converted_value(al, a_loc, convert_can, source_type, part_type, diag);
            source_type = ASRUtils::expr_type(*convert_can);
            source_type2 = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_pointer(source_type));
        }
    }
    if (cast_kind == error_case) {
      std::string allowed_types_str = type_names[dest_type2->type][1];
      std::string dest_type_str = type_names[dest_type2->type][0];
      std::string error_msg = "Only " + allowed_types_str + " can be assigned to " + dest_type_str;
      diag.add(Diagnostic(error_msg,
          Level::Error, Stage::Semantic, {Label("", {a_loc})}));
      throw SemanticAbort();
    } else if (cast_kind != no_cast_required) {
        ASR::expr_t *value=nullptr;
        ASR::expr_t *source_value = ASRUtils::expr_value(*convert_can);
        if (source_value && !ASRUtils::is_value_constant(source_value)) {
            // The value holds expressions that only the running program can
            // evaluate, as the shape of an automatic array does
            value = nullptr;
        } else if (source_value && ASR::is_a<ASR::ArrayConstant_t>(*source_value)
                && (is_extended_array_cast(source_value, dest_type2)
                    || is_array_cast_by_element((ASR::cast_kindType)cast_kind,
                        dest_type2))) {
            value = fold_array_cast_by_element(al, a_loc,
                ASR::down_cast<ASR::ArrayConstant_t>(source_value), dest_type2, diag);
        } else if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::RealToInteger) {
            if (ASRUtils::expr_value(*convert_can)) {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Integer_t>(*dest_type2))
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Real_t>(*ASRUtils::extract_type(ASRUtils::expr_type(*convert_can))))
                value = ASRUtils::expr_value(*convert_can);
                if (ASR::is_a<ASR::RealConstant_t>(*value)) {
                    ASR::RealConstant_t *r = ASR::down_cast<ASR::RealConstant_t>(value);
                    // kind=10 and kind=16 m_r is a pointer to the value's bytes
                    int src_kind = ASRUtils::extract_kind_from_ttype_t(r->m_type);
                    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                    if (dest_kind == 16) {
                        lf_int128 i128 = src_kind == 10
                            ? lf_i128_from_ld(ASRUtils::real_constant_get_r10(r))
                            : src_kind == 16
                            ? lf_i128_from_f128(ASRUtils::real_constant_get_r16(r))
                            : src_kind == 4
                            ? lf_i128_from_f32(static_cast<float>(r->m_r))
                            : lf_i128_from_f64(r->m_r);
                        value = ASRUtils::make_IntegerConstant_i16(al, a_loc, i128, dest_type2);
                    } else {
                        int64_t i = src_kind == 10
                            ? static_cast<int64_t>(ASRUtils::real_constant_get_r10(r))
                            : src_kind == 16
                            ? truncate_real16(ASRUtils::real_constant_get_r16(r))
                            : static_cast<int64_t>(r->m_r);
                        value = (ASR::expr_t *)ASR::make_IntegerConstant_t(al, a_loc,
                            i, dest_type2);
                    }
                } else {
                  LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*value));
                  ASR::ArrayConstant_t* array = ASR::down_cast<ASR::ArrayConstant_t>(value);
                  ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(array->m_type);
                  void *data = array->m_data;
                  size_t array_size = ASRUtils::get_fixed_size_of_array(array->m_type);
                  int kind = ASRUtils::extract_kind_from_ttype_t(array->m_type);
                  int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                  void *new_data = nullptr;
                  if (kind == 4 || kind == 8) {
                    if (dest_kind == 4) {
                      int *new_array = al.allocate<int>(array_size);
                      for (size_t i = 0; i < array_size; i++) {
                        if ( kind == 4 ) {
                          new_array[i] = static_cast<int>(((float*) data)[i]);
                        } else {
                          new_array[i] = static_cast<int>(((double*) data)[i]);
                        }
                      }
                      new_data = new_array;
                    } else if (dest_kind == 8) {
                      int64_t *new_array = al.allocate<int64_t>(array_size);
                      for (size_t i = 0; i < array_size; i++) {
                        if ( kind == 4 ) {
                          new_array[i] = static_cast<int64_t>(((float*) data)[i]);
                        } else {
                          new_array[i] = static_cast<int64_t>(((double*) data)[i]);
                        }
                      }
                      new_data = new_array;
                    } else if (dest_kind == 16) {
                      lf_int128 *new_array = al.allocate<lf_int128>(array_size);
                      for (size_t i = 0; i < array_size; i++) {
                        if ( kind == 4 ) {
                          new_array[i] = lf_i128_from_f32(((float*) data)[i]);
                        } else {
                          new_array[i] = lf_i128_from_f64(((double*) data)[i]);
                        }
                      }
                      new_data = new_array;
                    }
                  }
                  if (new_data) {
                    ASR::ttype_t* new_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, dest_type2->base.loc, dest_type2,
                                              array_type->m_dims, array_type->n_dims, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                    value = ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(al, value->base.loc,
                            new_data, new_array_type, array->m_storage_format));
                  } else if (dest_kind < 1000) {
                    // Preserve original value for PDT kind placeholders (>= 1000);
                    // ast_common_visitor.h clears it after initializer checks.
                    value = nullptr;
                  }
                }
            }
        } else if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::IntegerToReal) {
            if (ASRUtils::expr_value(*convert_can)) {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Real_t>(*dest_type2))
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Integer_t>(
                  *ASRUtils::extract_type(ASRUtils::expr_type(*convert_can))))
                value = ASRUtils::expr_value(*convert_can);
                if (ASR::is_a<ASR::IntegerConstant_t>(*value)) {
                    ASR::IntegerConstant_t *i = ASR::down_cast<ASR::IntegerConstant_t>(value);
                    int src_kind = ASRUtils::extract_kind_from_ttype_t(i->m_type);
                    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                    if (src_kind == 16) {
                        lf_int128 v = ASRUtils::int128_constant_get(i);
                        if (dest_kind == 10) {
                            value = ASRUtils::make_RealConstant_r10(al, a_loc,
                                lf_i128_to_ld(v), dest_type2);
                        } else if (ASRUtils::is_wide_float_kind(dest_kind)) {
                            value = ASRUtils::make_RealConstant_r16(al, a_loc,
                                lf_i128_to_f128(v), dest_type2);
                        } else if (dest_kind == 4) {
                            value = (ASR::expr_t *)ASR::make_RealConstant_t(al, a_loc,
                                static_cast<double>(lf_i128_to_f32(v)), dest_type2);
                        } else {
                            value = (ASR::expr_t *)ASR::make_RealConstant_t(al, a_loc,
                                lf_i128_to_f64(v), dest_type2);
                        }
                    } else if (dest_kind == 10) {
                        // kind=10 m_r is a pointer to the long double bytes
                        value = ASRUtils::make_RealConstant_r10(al, a_loc,
                            static_cast<long double>(i->m_n), dest_type2);
                    } else if (ASRUtils::is_wide_float_kind(dest_kind)) {
                        // kind=16 m_r is a pointer to the binary128 bytes;
                        // every int64 value is exact in binary128.
                        value = ASRUtils::make_RealConstant_r16(al, a_loc,
                            _lfortran_f128_from_int64(i->m_n), dest_type2);
                    } else {
                        double rval = ASRUtils::int64_to_kind_double(i->m_n, dest_kind);
                        value = ASRUtils::make_RealConstant_util(al, a_loc,
                            rval, dest_type2);
                    }
                } else {
                    LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*value));
                    ASR::ArrayConstant_t* array = ASR::down_cast<ASR::ArrayConstant_t>(value);
                    ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(array->m_type);
                    int kind = ASRUtils::extract_kind_from_ttype_t(array->m_type);
                    void *data = array->m_data;
                    size_t array_size = ASRUtils::get_fixed_size_of_array(array->m_type);
                    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                    void *new_data = nullptr;
                    if (dest_kind == 4) {
                        float *new_array = al.allocate<float>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                          if ( kind == 4) {
                            new_array[i] = float(((int*) data)[i]);
                          } else if ( kind == 8 ) {
                            new_array[i] = float(((int64_t*) data)[i]);
                          } else if ( kind == 2 ) {
                            new_array[i] = float(((int16_t*) data)[i]);
                          } else if ( kind == 1 ) {
                            new_array[i] = float(((int8_t*) data)[i]);
                          } else if ( kind == 16 ) {
                            lf_int128 v128;
                            std::memcpy(v128.bytes, static_cast<const uint8_t*>(data) + 16 * i, 16);
                            new_array[i] = lf_i128_to_f32(v128);
                          }
                        }
                        new_data = new_array;
                    } else if ( dest_kind == 8 ) {
                        double *new_array = al.allocate<double>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                          if ( kind == 4) {
                            new_array[i] = double(((int*) data)[i]);
                          } else if ( kind == 8 ) {
                            new_array[i] = double(((int64_t*) data)[i]);
                          } else if ( kind == 2 ) {
                            new_array[i] = double(((int16_t*) data)[i]);
                          } else if ( kind == 1 ) {
                            new_array[i] = double(((int8_t*) data)[i]);
                          } else if ( kind == 16 ) {
                            lf_int128 v128;
                            std::memcpy(v128.bytes, static_cast<const uint8_t*>(data) + 16 * i, 16);
                            new_array[i] = lf_i128_to_f64(v128);
                          }
                        }
                        new_data = new_array;
                    }
                    if (new_data) {
                        ASR::ttype_t* new_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, dest_type2->base.loc, dest_type2,
                                                  array_type->m_dims, array_type->n_dims, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                        value = ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(al, value->base.loc,
                            new_data, new_array_type, array->m_storage_format));
                    } else if (dest_kind < 1000) {
                        value = nullptr;
                    }
                }
            }
        } else if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::RealToReal) {
            if (ASRUtils::expr_value(*convert_can)) {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Real_t>(*dest_type2));
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Real_t>(*ASRUtils::extract_type(ASRUtils::expr_type(*convert_can))))
                value = ASRUtils::expr_value(*convert_can);
                if (ASR::is_a<ASR::RealConstant_t>(*value)) {
                    ASR::RealConstant_t *r = ASR::down_cast<ASR::RealConstant_t>(value);
                    int src_kind = ASRUtils::extract_kind_from_ttype_t(r->m_type);
                    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                    if (src_kind == 10) {
                        // kind=10 m_r is a pointer to the long double bytes.
                        // Widening to kind=16 is exact; the narrowing
                        // conversions round once, to the destination kind.
                        value = ASRUtils::make_RealConstant_from_r10(al, a_loc,
                            ASRUtils::real_constant_get_r10(r), dest_type2);
                    } else if (src_kind == 16 && dest_kind == 10) {
                        value = ASRUtils::make_RealConstant_r10(al, a_loc,
                            _lfortran_f128_to_long_double(
                                ASRUtils::real_constant_get_r16(r)), dest_type2);
                    } else if (dest_kind == 10) {
                        // real(4) and real(8) values are exact in real(10)
                        value = ASRUtils::make_RealConstant_util(al, a_loc,
                            r->m_r, dest_type2);
                    } else if (src_kind == 16) {
                        // kind=16 m_r is a pointer to the binary128 bytes.
                        lf_float128 v = ASRUtils::real_constant_get_r16(r);
                        value = dest_kind == 16
                            ? ASRUtils::make_RealConstant_r16(al, a_loc, v, dest_type2)
                            : ASRUtils::make_RealConstant_util(al, a_loc,
                                _lfortran_f128_to_double(v), dest_type2);
                    } else {
                        value = ASRUtils::make_RealConstant_util(al, a_loc,
                            r->m_r, dest_type2);
                    }
              } else {
                  LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*value));
                  ASR::ArrayConstant_t* array = ASR::down_cast<ASR::ArrayConstant_t>(value);
                  ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(array->m_type);
                  void *data = array->m_data;
                  size_t array_size = ASRUtils::get_fixed_size_of_array(array->m_type);
                  int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                  void *new_data = nullptr;
                  if (dest_kind == 4) {
                      float *new_array = al.allocate<float>(array_size);
                      for (size_t i = 0; i < array_size; i++) {
                        new_array[i] = static_cast<float>(((double*) data)[i]);
                      }
                      new_data = new_array;
                  } else if (dest_kind == 8) {
                      double *new_array = al.allocate<double>(array_size);
                      for (size_t i = 0; i < array_size; i++) {
                        new_array[i] = ((float*) data)[i];
                      }
                      new_data = new_array;
                  }
                  if (new_data) {
                      ASR::ttype_t* new_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, dest_type2->base.loc, dest_type2,
                                                array_type->m_dims, array_type->n_dims, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                      value = ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(al, value->base.loc,
                            new_data, new_array_type, array->m_storage_format));
                  } else if (dest_kind == 10) {
                      // the data of a constant array has no real(10) or complex(10) element: not folded
                      value = nullptr;
                  }
              }
            }
        } else if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::RealToComplex) {
            if (ASRUtils::expr_value(*convert_can)) {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Complex_t>(*ASRUtils::type_get_past_pointer(dest_type2)))
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Real_t>(*ASRUtils::extract_type(ASRUtils::expr_type(*convert_can))))
                value = ASRUtils::expr_value(*convert_can);
                if( ASR::is_a<ASR::RealConstant_t>(*value) ) {
                    ASR::RealConstant_t *r = ASR::down_cast<ASR::RealConstant_t>(value);
                    // kind=10 and kind=16 m_r is a pointer to the value's bytes
                    int src_kind = ASRUtils::extract_kind_from_ttype_t(r->m_type);
                    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                    if (dest_kind == 10 || (dest_kind == 16 && src_kind == 10)) {
                      // a ComplexConstant cannot hold a complex(10) value; a
                      // conversion between real(10) and real(16) is left to run time
                      value = ASRUtils::make_wide_complex_from_real(al, a_loc, value, dest_type2);
                    } else if (src_kind == 16 && dest_kind == 16) {
                      value = ASRUtils::make_ComplexConstant_r16(al, a_loc,
                          ASRUtils::real_constant_get_r16(r), _lfortran_f128_from_double(0.0), dest_type2);
                    } else {
                    double rval = src_kind == 10
                        ? ASRUtils::real_constant_get_r10(r)
                        : src_kind == 16
                        ? _lfortran_f128_to_double(ASRUtils::real_constant_get_r16(r))
                        : r->m_r;
                    value = (ASR::expr_t *)ASRUtils::make_ComplexConstant_util(al, a_loc,
                      rval, 0, dest_type2);
                    }
                } else {
                    LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*value));
                    ASR::ArrayConstant_t* array = ASR::down_cast<ASR::ArrayConstant_t>(value);
                    ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(array->m_type);
                    int kind = ASRUtils::extract_kind_from_ttype_t(array->m_type);
                    void *data = array->m_data;
                    size_t array_size = ASRUtils::get_fixed_size_of_array(array->m_type);
                    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                    void *new_data = nullptr;
                    if (dest_kind == 8) {
                        std::complex<double> *new_array = al.allocate<std::complex<double>>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                            if (kind == 4) {
                                new_array[i] = std::complex<double>(((float*)data)[i], 0);
                            } else if (kind == 8) {
                                new_array[i] = std::complex<double>(((double*)data)[i], 0);
                            }
                        }
                        new_data = new_array;
                    } else if (dest_kind == 4) {
                        std::complex<float> *new_array = al.allocate<std::complex<float>>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                            if (kind == 4) {
                                new_array[i] = std::complex<float>(((float*)data)[i], 0);
                            } else if (kind == 8) {
                                new_array[i] = std::complex<float>(static_cast<float>(((double*)data)[i]), 0);
                            }
                        }
                        new_data = new_array;
                    }
                    if (new_data) {
                        ASR::ttype_t* new_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, dest_type2->base.loc, dest_type2,
                                                  array_type->m_dims, array_type->n_dims, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                        value = ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(al, value->base.loc,
                            new_data, new_array_type, array->m_storage_format));
                    } else if (dest_kind == 10) {
                        // the data of a constant array has no real(10) or complex(10) element: not folded
                        value = nullptr;
                    }
                }
            }
        } else if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::ComplexToReal) {
            if (ASRUtils::expr_value(*convert_can)) {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Real_t>(*ASRUtils::type_get_past_pointer(dest_type2)))
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Complex_t>(*ASRUtils::extract_type(ASRUtils::expr_type(*convert_can))))
                value = ASRUtils::expr_value(*convert_can);
                if (ASR::is_a<ASR::ComplexConstructor_t>(*value) ||
                    (ASR::is_a<ASR::ComplexConstant_t>(*value) &&
                     ASRUtils::extract_kind_from_ttype_t(dest_type2) == 10)) {
                  // from or to complex(10), whose constant is a ComplexConstructor
                  value = ASRUtils::fold_wide_complex_cast(al, a_loc, value, ASR::cast_kindType::ComplexToReal, dest_type2);
                } else if (ASR::is_a<ASR::ComplexConstant_t>(*value)) {
                  value = ASRUtils::fold_complex_cast(al, a_loc,
                      ASR::down_cast<ASR::ComplexConstant_t>(value),
                      ASR::cast_kindType::ComplexToReal, dest_type2);
                } else {
                  value = nullptr;
                }
            }
        } else if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::ComplexToInteger) {
            if (ASRUtils::expr_value(*convert_can)) {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_pointer(dest_type2)))
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Complex_t>(*ASRUtils::extract_type(ASRUtils::expr_type(*convert_can))))
                value = ASRUtils::expr_value(*convert_can);
                if (ASR::is_a<ASR::ComplexConstant_t>(*value)) {
                  ASR::ComplexConstant_t *r = ASR::down_cast<ASR::ComplexConstant_t>(value);
                  int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                  if (dest_kind == 16) {
                    lf_int128 i128 = ASRUtils::complex_constant_is_r16(r)
                        ? lf_i128_from_f128(ASRUtils::complex_constant_re_r16(r))
                        : lf_i128_from_f64(ASRUtils::complex_constant_re(r));
                    value = ASRUtils::make_IntegerConstant_i16(al, a_loc, i128, dest_type2);
                  } else {
                    int64_t ival = ASRUtils::complex_constant_is_r16(r)
                        ? truncate_real16(ASRUtils::complex_constant_re_r16(r))
                        : static_cast<int64_t>(ASRUtils::complex_constant_re(r));
                    value = (ASR::expr_t *)ASR::make_IntegerConstant_t(al, a_loc,
                        ival, dest_type2);
                  }
                } else {
                  value = nullptr;
                }
            }
        } else if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::IntegerToInteger) {
            if (ASRUtils::expr_value(*convert_can)) {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Integer_t>(*dest_type2))
                LCOMPILERS_ASSERT(ASRUtils::is_integer(*ASRUtils::extract_type(ASRUtils::expr_type(*convert_can))))
                value = ASRUtils::expr_value(*convert_can);
                if( ASR::is_a<ASR::IntegerConstant_t>(*value) ) {
                    ASR::IntegerConstant_t *i = ASR::down_cast<ASR::IntegerConstant_t>(value);
                    int src_kind = ASRUtils::extract_kind_from_ttype_t(i->m_type);
                    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                    if (dest_kind == 16) {
                        value = ASRUtils::make_IntegerConstant_i16(al, a_loc,
                            ASRUtils::extract_int128_value(value), dest_type2);
                    } else if (src_kind == 16) {
                        int64_t ival = lf_i128_to_i64(ASRUtils::int128_constant_get(i));
                        value = (ASR::expr_t *)ASR::make_IntegerConstant_t(al, a_loc,
                            ival, dest_type2);
                    } else {
                        int64_t ival = i->m_n;
                        value = (ASR::expr_t *)ASR::make_IntegerConstant_t(al, a_loc,
                            ival, dest_type2);
                    }
                } else {
                    LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*value));
                    ASR::ArrayConstant_t* array = ASR::down_cast<ASR::ArrayConstant_t>(value);
                    ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(array->m_type);
                    int kind = ASRUtils::extract_kind_from_ttype_t(array->m_type);
                    void *data = array->m_data;
                    size_t array_size = ASRUtils::get_fixed_size_of_array(array->m_type);
                    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                    void *new_data = nullptr;
                    if (dest_kind == 4) {
                        int *new_array = al.allocate<int>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                          if ( kind == 8 ) {
                            new_array[i] = static_cast<int>(((int64_t*) data)[i]);
                          } else if ( kind == 2 ) {
                            new_array[i] = ((int16_t*) data)[i];
                          } else if ( kind == 1 ) {
                            new_array[i] = ((int8_t*) data)[i];
                          } else if ( kind == 16 ) {
                            lf_int128 v128;
                            std::memcpy(v128.bytes, static_cast<const uint8_t*>(data) + 16 * i, 16);
                            new_array[i] = static_cast<int>(lf_i128_to_i64(v128));
                          }
                        }
                        new_data = new_array;
                    } else if (dest_kind == 8) {
                        int64_t *new_array = al.allocate<int64_t>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                          if ( kind == 4) {
                            new_array[i] = ((int*) data)[i];
                          } else if ( kind == 2 ) {
                            new_array[i] = ((int16_t*) data)[i];
                          } else if ( kind == 1 ) {
                            new_array[i] = ((int8_t*) data)[i];
                          } else if ( kind == 16 ) {
                            lf_int128 v128;
                            std::memcpy(v128.bytes, static_cast<const uint8_t*>(data) + 16 * i, 16);
                            new_array[i] = lf_i128_to_i64(v128);
                          }
                        }
                        new_data = new_array;
                    } else if (dest_kind == 2) {
                        int16_t *new_array = al.allocate<int16_t>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                          if ( kind == 4) {
                            new_array[i] = ((int*) data)[i];
                          } else if ( kind == 8 ) {
                            new_array[i] = static_cast<int16_t>(((int64_t*) data)[i]);
                          } else if ( kind == 1 ) {
                            new_array[i] = ((int8_t*) data)[i];
                          } else if ( kind == 16 ) {
                            lf_int128 v128;
                            std::memcpy(v128.bytes, static_cast<const uint8_t*>(data) + 16 * i, 16);
                            new_array[i] = static_cast<int16_t>(lf_i128_to_i64(v128));
                          }
                        }
                        new_data = new_array;
                    } else if (dest_kind == 1) {
                        int8_t *new_array = al.allocate<int8_t>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                          if ( kind == 4) {
                            new_array[i] = ((int*) data)[i];
                          } else if ( kind == 8 ) {
                            new_array[i] = static_cast<int8_t>(((int64_t*) data)[i]);
                          } else if ( kind == 2) {
                            new_array[i] = static_cast<int8_t>(((int16_t*) data)[i]);
                          } else if ( kind == 16 ) {
                            lf_int128 v128;
                            std::memcpy(v128.bytes, static_cast<const uint8_t*>(data) + 16 * i, 16);
                            new_array[i] = static_cast<int8_t>(lf_i128_to_i64(v128));
                          }
                        }
                        new_data = new_array;
                    } else if (dest_kind == 16) {
                        lf_int128 *new_array = al.allocate<lf_int128>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                          if ( kind == 4) {
                            new_array[i] = lf_i128_from_i64(((int*) data)[i]);
                          } else if ( kind == 8 ) {
                            new_array[i] = lf_i128_from_i64(((int64_t*) data)[i]);
                          } else if ( kind == 2) {
                            new_array[i] = lf_i128_from_i64(((int16_t*) data)[i]);
                          } else if ( kind == 1 ) {
                            new_array[i] = lf_i128_from_i64(((int8_t*) data)[i]);
                          }
                        }
                        new_data = new_array;
                    }
                    if (new_data) {
                        ASR::ttype_t* new_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, dest_type2->base.loc, dest_type2,
                                                  array_type->m_dims, array_type->n_dims, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                        value = ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(al, value->base.loc,
                            new_data, new_array_type, array->m_storage_format));
                    } else if (dest_kind < 1000) {
                        value = nullptr;
                    }
                }
            }
        } else if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::IntegerToComplex) {
            if (ASRUtils::expr_value(*convert_can)) {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Complex_t>(*dest_type2))
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Integer_t>(*ASRUtils::extract_type(ASRUtils::expr_type(*convert_can))))
                value = ASRUtils::expr_value(*convert_can);
                if( ASR::is_a<ASR::IntegerConstant_t>(*value) ) {
                    ASR::IntegerConstant_t *i = ASR::down_cast<ASR::IntegerConstant_t>(value);
                    int src_kind = ASRUtils::extract_kind_from_ttype_t(i->m_type);
                    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                    if (src_kind == 16) {
                        lf_int128 v = ASRUtils::int128_constant_get(i);
                        if (dest_kind == 10) {
                            value = ASRUtils::make_ComplexConstant_r10(al, a_loc,
                                std::complex<long double>(lf_i128_to_ld(v), 0.0L), dest_type2);
                        } else if (dest_kind == 16) {
                            value = ASRUtils::make_ComplexConstant_r16(al, a_loc,
                                lf_i128_to_f128(v), _lfortran_f128_from_double(0.0), dest_type2);
                        } else if (dest_kind == 4) {
                            value = (ASR::expr_t *)ASRUtils::make_ComplexConstant_util(al, a_loc,
                                static_cast<double>(lf_i128_to_f32(v)), 0, dest_type2);
                        } else {
                            value = (ASR::expr_t *)ASRUtils::make_ComplexConstant_util(al, a_loc,
                                lf_i128_to_f64(v), 0, dest_type2);
                        }
                    } else if (dest_kind == 10) {
                        value = ASRUtils::make_wide_complex_from_integer(al, a_loc, i->m_n, dest_type2);
                    } else if (dest_kind == 16) {
                        value = ASRUtils::make_ComplexConstant_r16(al, a_loc,
                            _lfortran_f128_from_int64(i->m_n), _lfortran_f128_from_double(0.0), dest_type2);
                    } else {
                        value = (ASR::expr_t *)ASRUtils::make_ComplexConstant_util(al, a_loc,
                            ASRUtils::int64_to_kind_double(i->m_n, dest_kind), 0, dest_type2);
                    }
                } else {
                    LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*value));
                    ASR::ArrayConstant_t* array = ASR::down_cast<ASR::ArrayConstant_t>(value);
                    ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(array->m_type);
                    int kind = ASRUtils::extract_kind_from_ttype_t(array->m_type);
                    void *data = array->m_data;
                    size_t array_size = ASRUtils::get_fixed_size_of_array(array->m_type);
                    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                    void *new_data = nullptr;
                    if (dest_kind == 8) {
                        std::complex<double> *new_array = al.allocate<std::complex<double>>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                            if (kind == 4) {
                                new_array[i] = std::complex<double>(((int*)data)[i], 0);
                            } else if (kind == 8) {
                                new_array[i] = std::complex<double>(static_cast<double>(((int64_t*)data)[i]), 0);
                            } else if (kind == 2) {
                                new_array[i] = std::complex<double>(((int16_t*)data)[i], 0);
                            } else if (kind == 16) {
                                lf_int128 v128;
                                std::memcpy(v128.bytes, static_cast<const uint8_t*>(data) + 16 * i, 16);
                                new_array[i] = std::complex<double>(lf_i128_to_f64(v128), 0);
                            } else {
                                new_array[i] = std::complex<double>(((int8_t*)data)[i], 0);
                            }
                        }
                        new_data = new_array;
                    } else if (dest_kind == 4) {
                        std::complex<float> *new_array = al.allocate<std::complex<float>>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                            if (kind == 4) {
                                new_array[i] = std::complex<float>(static_cast<float>(((int*)data)[i]), 0);
                            } else if (kind == 8) {
                                new_array[i] = std::complex<float>(static_cast<float>(((int64_t*)data)[i]), 0);
                            } else if (kind == 2) {
                                new_array[i] = std::complex<float>(((int16_t*)data)[i], 0);
                            } else if (kind == 16) {
                                lf_int128 v128;
                                std::memcpy(v128.bytes, static_cast<const uint8_t*>(data) + 16 * i, 16);
                                new_array[i] = std::complex<float>(lf_i128_to_f32(v128), 0);
                            } else {
                                new_array[i] = std::complex<float>(((int8_t*)data)[i], 0);
                            }
                        }
                        new_data = new_array;
                    }
                    if (new_data) {
                        ASR::ttype_t* new_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, dest_type2->base.loc, dest_type2,
                                                  array_type->m_dims, array_type->n_dims, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                        value = ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(al, value->base.loc,
                            new_data, new_array_type, array->m_storage_format));
                    } else if (dest_kind < 1000) {
                        value = nullptr;
                    }
                }
            }
        } else if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::ComplexToComplex) {
            if (ASRUtils::expr_value(*convert_can)) {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Complex_t>(*dest_type2))
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Complex_t>(*ASRUtils::extract_type(ASRUtils::expr_type(*convert_can))))
                value = ASRUtils::expr_value(*convert_can);
                if( ASR::is_a<ASR::ComplexConstructor_t>(*value) ||
                    (ASR::is_a<ASR::ComplexConstant_t>(*value) &&
                     ASRUtils::extract_kind_from_ttype_t(dest_type2) == 10) ) {
                    // from or to complex(10), whose constant is a ComplexConstructor
                    value = ASRUtils::fold_wide_complex_cast(al, a_loc, value, ASR::cast_kindType::ComplexToComplex, dest_type2);
                } else if( ASR::is_a<ASR::ComplexConstant_t>(*value) ) {
                    value = ASRUtils::fold_complex_cast(al, a_loc,
                        ASR::down_cast<ASR::ComplexConstant_t>(value),
                        ASR::cast_kindType::ComplexToComplex, dest_type2);
                } else {
                    LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*value));
                    ASR::ArrayConstant_t* array = ASR::down_cast<ASR::ArrayConstant_t>(value);
                    ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(array->m_type);
                    void *data = array->m_data;
                    size_t array_size = ASRUtils::get_fixed_size_of_array(array->m_type);
                    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                    void *new_data = nullptr;

                    if (dest_kind == 8) {
                        std::complex<double> *new_array = al.allocate<std::complex<double>>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                            new_array[i] = std::complex<double>(((std::complex<float>*)data)[i]);
                        }
                        new_data = new_array;
                    } else if (dest_kind == 4) {
                        std::complex<float> *new_array = al.allocate<std::complex<float>>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                            new_array[i] = std::complex<float>(((std::complex<double>*)data)[i]);
                        }
                        new_data = new_array;
                    }

                    if (new_data) {
                        ASR::ttype_t* new_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, dest_type2->base.loc, dest_type2,
                                                          array_type->m_dims, array_type->n_dims, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                        value = ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(al, value->base.loc,
                            new_data, new_array_type, array->m_storage_format));
                    } else if (dest_kind == 10) {
                        // the data of a constant array has no real(10) or complex(10) element: not folded
                        value = nullptr;
                    }
                }
            }
        } else if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::LogicalToLogical) {
            if (ASRUtils::expr_value(*convert_can)) {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Logical_t>(*dest_type2))
                value = ASRUtils::expr_value(*convert_can);
                if (ASR::is_a<ASR::LogicalConstant_t>(*value)) {
                    ASR::LogicalConstant_t *l = ASR::down_cast<ASR::LogicalConstant_t>(value);
                    value = (ASR::expr_t *)ASR::make_LogicalConstant_t(al, a_loc,
                        l->m_value, dest_type2);
                } else if (ASR::is_a<ASR::ArrayConstant_t>(*value)) {
                    ASR::ArrayConstant_t* array = ASR::down_cast<ASR::ArrayConstant_t>(value);
                    ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(array->m_type);
                    bool *data = (bool*) array->m_data;
                    size_t array_size = ASRUtils::get_fixed_size_of_array(array->m_type);
                    bool *new_array = al.allocate<bool>(array_size);
                    for (size_t i = 0; i < array_size; i++) {
                        new_array[i] = data[i];
                    }
                    ASR::ttype_t* new_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, dest_type2->base.loc, dest_type2,
                                                      array_type->m_dims, array_type->n_dims, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                    value = ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(al, value->base.loc,
                                            new_array, new_array_type, array->m_storage_format));
                }
            }
        } else if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::LogicalToInteger) {
            diag.semantic_warning_label("Extension: Conversion from Logical To Integer", {a_loc}, "");
            if (ASRUtils::expr_value(*convert_can)) {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Integer_t>(*dest_type2))
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Logical_t>(*ASRUtils::extract_type(ASRUtils::expr_type(*convert_can))))
                value = ASRUtils::expr_value(*convert_can);
                if (ASR::is_a<ASR::LogicalConstant_t>(*value)) {
                    ASR::LogicalConstant_t *l = ASR::down_cast<ASR::LogicalConstant_t>(value);
                    int64_t ival = l->m_value ? 1 : 0;
                    value = ASRUtils::make_IntegerConstant_util(al, a_loc,
                        ival, dest_type2);
                } else {
                    LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*value));
                    ASR::ArrayConstant_t* array = ASR::down_cast<ASR::ArrayConstant_t>(value);
                    ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(array->m_type);
                    bool *data = (bool*) array->m_data;
                    size_t array_size = ASRUtils::get_fixed_size_of_array(array->m_type);
                    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type2);
                    void *new_data = nullptr;
                    if (dest_kind == 4) {
                        int *new_array = al.allocate<int>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                            new_array[i] = data[i] ? 1 : 0;
                        }
                        new_data = new_array;
                    } else if (dest_kind == 8) {
                        int64_t *new_array = al.allocate<int64_t>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                            new_array[i] = data[i] ? 1 : 0;
                        }
                        new_data = new_array;
                    } else if (dest_kind == 2) {
                        int16_t *new_array = al.allocate<int16_t>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                            new_array[i] = data[i] ? 1 : 0;
                        }
                        new_data = new_array;
                    } else if (dest_kind == 1) {
                        int8_t *new_array = al.allocate<int8_t>(array_size);
                        for (size_t i = 0; i < array_size; i++) {
                            new_array[i] = data[i] ? 1 : 0;
                        }
                        new_data = new_array;
                    }
                    if (new_data) {
                        ASR::ttype_t* new_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, dest_type2->base.loc, dest_type2,
                                                          array_type->m_dims, array_type->n_dims, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                        value = ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(al, value->base.loc,
                            new_data, new_array_type, array->m_storage_format));
                    }
                }
            }
        } else if ((ASR::cast_kindType)cast_kind == ASR::cast_kindType::StringToString) {
            LCOMPILERS_ASSERT(ASR::is_a<ASR::String_t>(*dest_type2))
            LCOMPILERS_ASSERT(ASR::is_a<ASR::String_t>(*source_type2))
            ASR::String_t *src_str = ASR::down_cast<ASR::String_t>(source_type2);
            ASR::String_t *dst_str = ASR::down_cast<ASR::String_t>(dest_type2);
            // A character-kind cast preserves the source length; padding,
            // truncation, or reallocation is handled by the enclosing assignment.
            dest_type2 = ASRUtils::TYPE(ASR::make_String_t(
                al, dst_str->base.base.loc, dst_str->m_kind,
                src_str->m_len, src_str->m_len_kind,
                ASR::string_physical_typeType::DescriptorString));
            dest_type = dest_type2;
            if (ASRUtils::expr_value(*convert_can)) {
                value = ASRUtils::expr_value(*convert_can);
                if (ASR::is_a<ASR::StringConstant_t>(*value)) {
                    value = ASRUtils::convert_string_constant_kind(al, a_loc,
                        ASR::down_cast<ASR::StringConstant_t>(value),
                        checked_integer_cast<int>(dst_str->m_kind));
                } else {
                    value = nullptr;
                }
            }
        }

      if( !ASRUtils::is_array(source_type) ) {
          dest_type = dest_type2;
      } else {
          // The converted value is not itself a pointer or allocatable, even
          // when the entity it is converted for (e.g. an associate name) is one.
          dest_type = ASRUtils::type_get_past_allocatable_pointer(dest_type);
      }
      if( ASRUtils::is_array(source_type) && !ASRUtils::is_array(dest_type) ) {
          ASR::dimension_t* m_dims = nullptr;
          size_t n_dims = ASRUtils::extract_dimensions_from_ttype(source_type, m_dims);
          dest_type = ASRUtils::make_Array_t_util(
            al, source_type->base.loc, dest_type, m_dims, n_dims);
      }

      *convert_can = (ASR::expr_t *)ASR::make_Cast_t(
          al, a_loc, *convert_can, (ASR::cast_kindType)cast_kind, dest_type,
          value, nullptr);
    }
  }

  /*
   * Deduces the candidate which is to be casted
   * based on the priority of types.
   *
   * @param left ASR::expr_t** Address of the pointer to left
   *                           element in the operation.
   * @param right ASR::expr_t** Address of the pointer to right
   *                            element in the operation.
   * @param left_type ASR::ttype_t* Pointer to the type of left element.
   * @param right_type ASR::ttype_t* Pointer to the type of right element.
   * @param conversion_cand ASR::expr_t**& Reference to the address of
   *                                      the pointer of conversion
   *                                      candidate.
   * @param source_type ASR::ttype_t** For storing the address of pointer
   *                                  to source type.
   * @param dest_type ASR::ttype_t** For stroing the address of pointer to
   *                                destination type.
   *
   * Note
   * ====
   *
   * Address of pointer have been used so that the contents
   * of the pointer variables are modified which are then
   * used in making the node of different operations. If directly
   * the pointer values are used, then no effect on left or right
   * is observed and ASR construction fails.
   */
  static void find_conversion_candidate(ASR::expr_t **left, ASR::expr_t **right,
                                        ASR::ttype_t *left_type,
                                        ASR::ttype_t *right_type,
                                        ASR::expr_t **&conversion_cand,
                                        ASR::ttype_t **source_type,
                                        ASR::ttype_t **dest_type) {

    ASR::ttype_t *left_type2 = ASRUtils::type_get_past_array(
      ASRUtils::type_get_past_pointer(left_type));
    ASR::ttype_t *right_type2 = ASRUtils::type_get_past_array(
      ASRUtils::type_get_past_pointer(right_type));
    LCOMPILERS_ASSERT(left_type2->type < num_types);
    LCOMPILERS_ASSERT(right_type2->type < num_types);
    int left_type_p = type_priority[left_type2->type];
    int right_type_p = type_priority[right_type2->type];
    int left_kind = 0, right_kind = 1;
    left_kind = ASRUtils::extract_kind_from_ttype_t(left_type2);
    right_kind = ASRUtils::extract_kind_from_ttype_t(right_type2);

    if (left_type_p > right_type_p) {
      conversion_cand = right;
      *source_type = right_type;
      *dest_type = left_type;
    } else if (left_type_p == right_type_p) {
      // both are of same priority, then the one with lower kind is chosen to be cast to the higher kind
      if (left_kind >= right_kind) {
        conversion_cand = right;
        *source_type = right_type;
        *dest_type = left_type;
      } else if (left_kind < right_kind) {
        conversion_cand = left;
        *source_type = left_type;
        *dest_type = right_type;
      }
    } else {
      conversion_cand = left;
      *source_type = left_type;
      *dest_type = right_type;
    }
  }

  static int get_type_priority(ASR::ttypeType type_kind) {
    return type_priority[(int) type_kind];
  }
};
} // namespace LCompilers::LFortran

#endif /* LFORTRAN_SEMANTICS_ASR_IMPLICIT_CAST_RULES_H */
