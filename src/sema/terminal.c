#include "sema/terminal.h"

#include "lexer.h"
#include "parsing/data_type.h"
#include "parsing/type.h"
#include "sema/expression.h"
#include "sema/utils.h"
#include "utils.h"
#include "llvm/type_definition.h"

#include <assert.h>
#include <errno.h>
#include <inttypes.h>
#include <stdio.h>
#include <string.h>

#define INT_BASE 10

static DataType LENGTH_TYPE = {.d_kind = D_PRIMITIVE, .d_union = {.p_type = P_I32}};

int field_assignment_compare(const void *item1, const void *item2);

unsigned char analyse_array_length_access(StructAccess *struct_access, const DataType *expr_type,
                                          const Identifier *ident);
unsigned char analyse_struct_field_access(SemaState *state, StructAccess *struct_access, const DataType *expr_type,
                                          const StructType *struct_type);
unsigned char convert_signed_int_to_lit(PrimitiveLiteral *primitive_lit, const char *int_str);
unsigned char convert_unsigned_int_to_lit(PrimitiveLiteral *primitive_lit, const char *int_str);

unsigned char analyse_string_array_access(ArrayAccess *array_access, const DataType *expr_type,
                                          const Identifier *ident);

unsigned char analyse_func_call_internal(SemaState *state, const Function *func, const FunctionCall *func_call,
                                         const DataType *expr_type);

unsigned char analyse_func_call(SemaState *state, const FunctionCall *func_call, const DataType *expr_type) {
  const Function *func = get_function(&state->module->functions, func_call->name);
  if (func == NULL) {
    fprintf(stderr, "Undefined function: %s\n", func_call->name);
    return 1;
  }

  return analyse_func_call_internal(state, func, func_call, expr_type);
}

unsigned char analyse_ident_key(SemaState *state, IdentifierKey *ident_key, const DataType *expr_type) {
  const Identifier *ident = get_identifier(state, ident_key->name);
  if (ident == NULL) {
    fprintf(stderr, "Undefined variable: %s\n", ident_key->name);
    return 1;
  }

  if (!do_data_types_match(expr_type, &ident->d_type)) {
    fprintf(stderr, "Variable %s does not have expected type %s\n", ident->name, d_type_to_string(expr_type));
    return 1;
  }

  ident_key->scope = ident->scope;

  return 0;
}

unsigned char analyse_primitive_literal(PrimitiveLiteral *primitive_lit, const Token *sign, const DataType *expr_type) {
  switch (primitive_lit->tok->t_type) {
  case T_NUMERIC_LIT:
    if (!is_integer_type(expr_type)) {
      fprintf(stderr, "Numeric literal %s used in non-numerical expression type: %s\n", primitive_lit->tok->item,
              d_type_to_string(expr_type));
      return 1;
    }
    const bool is_negative = sign != NULL && sign->t_type == T_MINUS;
    return analyse_numeric_literal(primitive_lit, is_negative, expr_type);
  case T_TRUE:
  case T_FALSE:
    if (expr_type->d_kind != D_PRIMITIVE || expr_type->d_union.p_type != P_BOOL) {
      fprintf(stderr, "Boolean literal %s used in non-boolean expression type: %s\n", primitive_lit->tok->item,
              d_type_to_string(expr_type));
      return 1;
    }

    primitive_lit->d_type = expr_type;
    primitive_lit->l_union.b = primitive_lit->tok->t_type == T_TRUE;
    return 0;
  case T_CHARACTER_LIT:
    if (expr_type->d_kind != D_PRIMITIVE || expr_type->d_union.p_type != P_CHAR) {
      fprintf(stderr, "Character literal %s used in non-character expression type %s\n", primitive_lit->tok->item,
              d_type_to_string(expr_type));
      return 1;
    }

    assert(strlen(primitive_lit->tok->item) == 1);
    primitive_lit->d_type = expr_type;
    primitive_lit->l_union.chr = primitive_lit->tok->item[0];
    return 0;
  default:
    fprintf(stderr, "Unexpected token type for terminal expression: %s\n",
            t_type_to_string(primitive_lit->tok->t_type));
    return 1;
  }

  return 0;
}

unsigned char analyse_struct_literal(SemaState *state, StructLiteral *struct_lit, const DataType *expr_type) {
  assert(expr_type->d_kind == D_STRUCT);
  struct_lit->d_type = expr_type;

  const TypeDefinition *object_type = get_type_def(&state->module->type_defs, expr_type->d_union.s_type.name);
  if (object_type == NULL) {
    fprintf(stderr, "Unable to find type definition for provided data type: %s\n", d_type_to_string(expr_type));
    return 1;
  }

  const StructDefinition *struct_def = &object_type->td_union.s_def;

  if (struct_def->fields.count != struct_lit->field_assignments.count) {
    fprintf(stderr, "Expected %zu fields in struct literal, got %zu\n", struct_def->fields.count,
            struct_lit->field_assignments.count);
    return 1;
  }

  const char *provided_fields[struct_def->fields.count];
  size_t num_provided_fields = 0;

  qsort(struct_lit->field_assignments.elements, struct_lit->field_assignments.count, sizeof(FieldAssignment),
        field_assignment_compare);

  for (size_t i = 0; i < struct_lit->field_assignments.count; i++) {
    const Field *field_def = NULL;
    FieldAssignment *current_field = &struct_lit->field_assignments.elements[i];

    for (size_t i = 0; i < struct_def->fields.count; i++) {
      const size_t ident_idx = struct_def->fields.elements[i].ident_idx;
      const Identifier *ident = &state->module->identifiers.elements[ident_idx];
      if (strcmp(ident->name, current_field->name) == 0) {
        field_def = &struct_def->fields.elements[i];
      }
    }

    if (field_def == NULL) {
      fprintf(stderr, "Field %s is not present in struct %s\n", current_field->name, struct_def->name);
      return 1;
    }

    for (size_t i = 0; i < num_provided_fields; i++) {
      if (strcmp(provided_fields[i], current_field->name) == 0) {
        fprintf(stderr, "Field %s provided multiple times in struct literal\n", current_field->name);
        return 1;
      }
    }
    provided_fields[num_provided_fields++] = current_field->name;

    if (analyse_expression(state, &current_field->expression, &field_def->d_type) != 0) {
      fprintf(stderr, "Failed to analyse expression for field: %s\n", current_field->name);
      return 1;
    }
  }

  return 0;
}

unsigned char analyse_struct_access(SemaState *state, StructAccess *struct_access, const DataType *expr_type) {
  const Identifier *ident = get_identifier(state, struct_access->ident_key.name);
  if (ident == NULL) {
    fprintf(stderr, "Undefined variable: %s\n", struct_access->ident_key.name);
    return 1;
  }

  // Array length access is treated as struct access (internally an array is a struct)
  switch (ident->d_type.d_kind) {
  case D_STRUCT:
    const StructType *struct_type = &ident->d_type.d_union.s_type;
    if (analyse_struct_field_access(state, struct_access, expr_type, struct_type) != 0) {
      return 1;
    }
    struct_access->ident_key.scope = ident->scope;
    struct_access->variable = ident->d_type.variable;
    return 0;
  case D_ARRAY:
  case D_STRING:
    return analyse_array_length_access(struct_access, expr_type, ident);
  case D_POINTER:
    const PointerType *ptr_type = &ident->d_type.d_union.ptr_type;
    // TODO: Support for accessing array items and array length via pointer
    if (ptr_type->element_type->d_kind != D_STRUCT) {
      fprintf(stderr, "Invalid Identifier kind %s for struct acccess\n", d_type_to_string(ptr_type->element_type));
      return 1;
    }

    const StructType *element_type = &ptr_type->element_type->d_union.s_type;
    if (analyse_struct_field_access(state, struct_access, expr_type, element_type) != 0) {
      return 1;
    }

    struct_access->ident_key.scope = ident->scope;
    struct_access->variable = ptr_type->element_type->variable;
    return 0;
  default:
    fprintf(stderr, "Invalid Identifier kind %s for struct acccess\n", d_type_to_string(&ident->d_type));
    return 1;
  }
}

unsigned char analyse_array_literal(SemaState *state, ArrayLiteral *array_lit, const DataType *expr_type) {
  if (expr_type->d_kind != D_ARRAY) {
    fprintf(stderr, "Attempted to use array literal in non-array type: %s\n", d_type_to_string(expr_type));
    return 1;
  }

  array_lit->d_type = expr_type;
  const ArrayType *array_type = &expr_type->d_union.a_type;

  for (size_t i = 0; i < array_lit->items.count; i++) {
    if (analyse_expression(state, &array_lit->items.elements[i], array_type->element_type) != 0) {
      fprintf(stderr, "Failed to analyse expression for array item\n");
      return 1;
    }
  }

  return 0;
}

unsigned char analyse_array_access(SemaState *state, ArrayAccess *array_access, const DataType *expr_type) {
  const Identifier *ident = get_identifier(state, array_access->ident_key.name);
  if (ident == NULL) {
    fprintf(stderr, "Undefined variable: %s\n", array_access->ident_key.name);
    return 1;
  }
  assert(ident->d_type.d_kind == D_ARRAY || ident->d_type.d_kind == D_STRING);

  // TODO: Test what happens with negative array access
  char *int_str = numeric_tok_to_str(array_access->idx_tok, false);
  if (int_str == NULL) {
    return 1;
  }

  char *parse_end_ptr;
  const uintmax_t parsed_int = strtoumax(int_str, &parse_end_ptr, INT_BASE);
  if (*parse_end_ptr != '\0') {
    fprintf(stderr, "Failed to convert numerical token %s into index\n", int_str);
    return 1;
  }

  array_access->idx = (size_t)parsed_int;

  if (ident->d_type.d_kind == D_STRING) {
    return analyse_string_array_access(array_access, expr_type, ident);
  }

  int64_t length = ident->d_type.d_union.a_type.length;
  if (length != -1 && array_access->idx >= (size_t)length) {
    fprintf(stderr, "Array index %zu out of bounds for length %lld\n", array_access->idx, length);
    return 1;
  }

  DataType *element_type = ident->d_type.d_union.a_type.element_type;
  if (expr_type != NULL && !do_data_types_match(element_type, expr_type)) {
    fprintf(stderr, "Expected type %s, got %s\n", d_type_to_string(expr_type), d_type_to_string(element_type));
    return 1;
  }

  array_access->d_type = element_type;
  array_access->ident_key.scope = ident->scope;
  array_access->variable = ident->d_type.d_union.a_type.element_type->variable;

  return 0;
}

unsigned char analyse_numeric_literal(PrimitiveLiteral *numeric_lit, bool is_negative, const DataType *expr_type) {
  assert(numeric_lit->tok->t_type == T_NUMERIC_LIT && numeric_lit->tok->item != NULL);
  numeric_lit->d_type = expr_type;
  assert(numeric_lit->d_type->d_kind == D_PRIMITIVE);

  char *numeric_str = numeric_tok_to_str(numeric_lit->tok, is_negative);
  if (numeric_str == NULL) {
    return 1;
  }

  const PrimitiveType p_type = numeric_lit->d_type->d_union.p_type;

  unsigned char result = 0;
  if (p_type == P_I8 || p_type == P_I16 || p_type == P_I32 || p_type == P_I64) {
    result = convert_signed_int_to_lit(numeric_lit, numeric_str);
  } else {
    result = convert_unsigned_int_to_lit(numeric_lit, numeric_str);
  }

  free(numeric_str);
  return result;
}

unsigned char analyse_module_access(SemaState *state, ModuleAccess *module_access, const DataType *expr_type) {
  const Module *module = get_module(&state->module->includes, module_access->module_name);
  if (module == NULL) {
    fprintf(stderr, "Undefined module: %s\n", module_access->module_name);
    return 1;
  }

  const Function *func = get_function(&module->functions, module_access->function_call.name);
  if (func == NULL) {
    fprintf(stderr, "Undefined function %s in module %s\n", module_access->function_call.name,
            module_access->module_name);
    return 1;
  }

  return analyse_func_call_internal(state, func, &module_access->function_call, expr_type);
}

unsigned char convert_signed_int_to_lit(PrimitiveLiteral *primitive_lit, const char *int_str) {
  assert(primitive_lit->d_type->d_kind == D_PRIMITIVE);

  char *parse_end_ptr;
  const intmax_t parsed_int = strtoimax(int_str, &parse_end_ptr, INT_BASE);
  if (*parse_end_ptr != '\0' || errno == ERANGE) {
    fprintf(stderr, "Failed to convert numerical token %s into integer\n", int_str);
    return 1;
  }

  switch (primitive_lit->d_type->d_union.p_type) {
  case P_I8:
    if (!number_in_range(parsed_int, INT8_MIN, INT8_MAX)) {
      fprintf(stderr, "Value %jd does not fit in i8 integer\n", parsed_int);
      return 1;
    }
    primitive_lit->l_union.i8 = (int8_t)parsed_int;
    return 0;
  case P_I16:
    if (!number_in_range(parsed_int, INT16_MIN, INT16_MAX)) {
      fprintf(stderr, "Value %jd does not fit in i16 integer\n", parsed_int);
      return 1;
    }
    primitive_lit->l_union.i16 = (int16_t)parsed_int;
    return 0;
  case P_I32:
    if (!number_in_range(parsed_int, INT32_MIN, INT32_MAX)) {
      fprintf(stderr, "Value %jd does not fit in i32 integer\n", parsed_int);
      return 1;
    }
    primitive_lit->l_union.i32 = (int32_t)parsed_int;
    return 0;
  case P_I64:
    if (!number_in_range(parsed_int, INT64_MIN, INT64_MAX)) {
      fprintf(stderr, "Value %jd does not fit in i64 integer\n", parsed_int);
      return 1;
    }
    primitive_lit->l_union.i64 = (int64_t)parsed_int;
    return 0;
  default:
    assert(false);
  }
}

unsigned char convert_unsigned_int_to_lit(PrimitiveLiteral *primitive_lit, const char *int_str) {
  assert(primitive_lit->d_type->d_kind == D_PRIMITIVE);

  if (int_str[0] == '-') {
    fprintf(stderr, "Unable to convert negative value %s to unsigned integer\n", int_str);
    return 1;
  }

  char *parse_end_ptr;
  const uintmax_t parsed_int = strtoumax(int_str, &parse_end_ptr, INT_BASE);
  if (*parse_end_ptr != '\0' || errno == ERANGE) {
    fprintf(stderr, "Failed to convert numerical token %s into integer\n", int_str);
    return 1;
  }

  switch (primitive_lit->d_type->d_union.p_type) {
  case P_U8:
    if (!number_in_range(parsed_int, 0, UINT8_MAX)) {
      fprintf(stderr, "Value %jd does not fit in u8 integer\n", parsed_int);
      return 1;
    }
    primitive_lit->l_union.u8 = (uint8_t)parsed_int;
    return 0;
  case P_U16:
    if (!number_in_range(parsed_int, 0, UINT16_MAX)) {
      fprintf(stderr, "Value %jd does not fit in u16 integer\n", parsed_int);
      return 1;
    }
    primitive_lit->l_union.u16 = (uint16_t)parsed_int;
    return 0;
  case P_U32:
    if (!number_in_range(parsed_int, 0, UINT32_MAX)) {
      fprintf(stderr, "Value %jd does not fit in u32 integer\n", parsed_int);
      return 1;
    }
    primitive_lit->l_union.u32 = (uint32_t)parsed_int;
    return 0;
  case P_U64:
    if (!number_in_range(parsed_int, 0, UINT64_MAX)) {
      fprintf(stderr, "Value %jd does not fit in u64 integer\n", parsed_int);
      return 1;
    }
    primitive_lit->l_union.u64 = (uint64_t)parsed_int;
    return 0;
  default:
    assert(false);
  }
}

int field_assignment_compare(const void *item1, const void *item2) {
  const FieldAssignment *field_assign1 = (FieldAssignment *)item1;
  const FieldAssignment *field_assign2 = (FieldAssignment *)item2;
  return strcmp(field_assign1->name, field_assign2->name);
}

unsigned char analyse_array_length_access(StructAccess *struct_access, const DataType *expr_type,
                                          const Identifier *ident) {
  if (struct_access->num_field_nestings != 1) {
    fprintf(stderr, "Nested array field accessing not supported\n");
    return 1;
  }

  if (strcmp("length", struct_access->field_names[0]) != 0) {
    fprintf(stderr, "Only the length property can be accessed for arrays\n");
    return 1;
  }

  struct_access->field_idxs = malloc(sizeof(size_t) * struct_access->num_field_nestings);
  assert(struct_access->field_idxs != NULL);

  struct_access->field_idxs[0] = ARRAY_LENGTH_FIELD_IDX;

  if (expr_type != NULL && !do_data_types_match(&LENGTH_TYPE, expr_type)) {
    fprintf(stderr, "Expected type %s, but was an array length expression\n", d_type_to_string(expr_type));
    return 1;
  }

  struct_access->d_type = &LENGTH_TYPE;
  struct_access->ident_key.scope = ident->scope;
  struct_access->variable = ident->d_type.variable;

  return 0;
}
unsigned char analyse_struct_field_access(SemaState *state, StructAccess *struct_access, const DataType *expr_type,
                                          const StructType *struct_type) {
  Field *field = NULL;
  size_t current_nested_level = 0;

  const StructType *current_type = struct_type;
  struct_access->field_idxs = malloc(sizeof(size_t) * struct_access->num_field_nestings);
  assert(struct_access->field_idxs != NULL);

  while (current_nested_level < struct_access->num_field_nestings) {
    const TypeDefinition *type_def = get_type_def(&state->module->type_defs, current_type->name);
    if (current_nested_level == 0) {
      struct_access->type_def = type_def;
    }

    assert(type_def->td_kind == TD_STRUCT);
    const StructDefinition *struct_def = &type_def->td_union.s_def;

    bool found = false;
    for (size_t i = 0; i < struct_def->fields.count; i++) {
      field = &struct_def->fields.elements[i];
      // TODO: This doesn't really make sense for the field to be an identifier, should look to change this
      const Identifier *ident = &state->module->identifiers.elements[field->ident_idx];
      if (strcmp(ident->name, struct_access->field_names[current_nested_level]) == 0) {
        field = &struct_def->fields.elements[i];
        struct_access->field_idxs[current_nested_level] = i;
        found = true;
        break;
      }
    }

    if (!found) {
      field = NULL;
      break;
    }

    current_nested_level += 1;
    if (field->d_type.d_kind != D_STRUCT) {
      break;
    }

    current_type = &field->d_type.d_union.s_type;
  }

  char *field_name = join_strings(struct_access->field_names, struct_access->num_field_nestings, '.');
  if (field == NULL || current_nested_level < struct_access->num_field_nestings) {
    fprintf(stderr, "Undefined field %s for struct %s\n", field_name, struct_access->type_def->td_union.s_def.name);
    free(field_name);
    return 1;
  }

  if (expr_type != NULL && !do_data_types_match(&field->d_type, expr_type)) {
    fprintf(stderr, "Field %s expected type %s, got %s\n", field_name, d_type_to_string(expr_type),
            d_type_to_string(&field->d_type));
    free(field_name);
    return 1;
  }

  struct_access->d_type = &field->d_type;

  free(field_name);
  return 0;
}

unsigned char analyse_string_literal(SemaState *state, StringLiteral *string_lit, const DataType *expr_type) {
  assert(string_lit->str != NULL && expr_type != NULL);
  if (!state->requires_array_type) {
    state->requires_array_type = true;
  }
  string_lit->d_type = expr_type;
  return 0;
}

unsigned char analyse_string_array_access(ArrayAccess *array_access, const DataType *expr_type,
                                          const Identifier *ident) {
  int64_t length = ident->d_type.d_union.str_type.length;
  if (length != -1 && array_access->idx >= (size_t)length) {
    fprintf(stderr, "Array index %zu out of bounds for string length %lld\n", array_access->idx, length);
    return 1;
  }

  if (expr_type != NULL && (expr_type->d_kind != D_PRIMITIVE || expr_type->d_union.p_type != P_CHAR)) {
    fprintf(stderr, "Expected type %s, got %s\n", d_type_to_string(expr_type), p_type_to_string(P_CHAR));
    return 1;
  }

  array_access->d_type = expr_type;
  array_access->ident_key.scope = ident->scope;
  // String items are always constant
  array_access->variable = false;

  return 0;
}

unsigned char analyse_func_call_internal(SemaState *state, const Function *func, const FunctionCall *func_call,
                                         const DataType *expr_type) {
  if (func_call->parameters.count != func->parameters.count) {
    fprintf(stderr, "Mismatched number of parameters in function call, expected %zu, got %zu\n", func->parameters.count,
            func_call->parameters.count);
    return 1;
  }

  for (size_t i = 0; i < func_call->parameters.count; i++) {
    if (analyse_expression(state, &func_call->parameters.elements[i], &func->parameters.elements[i].d_type) != 0) {
      fprintf(stderr, "Failed to analyse parameter expression\n");
      return 1;
    }
  }

  if (!do_data_types_match(&func->return_type, expr_type)) {
    fprintf(stderr, "Function %s does not return expected type %s\n", func->name, d_type_to_string(expr_type));
    return 1;
  }

  return 0;
}
