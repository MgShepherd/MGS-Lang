#include "parsing/type.h"
#include "sema/data_type.h"
#include "sema/utils.h"
#include <assert.h>
#include <stdio.h>
#include <string.h>

int64_t get_array_length(SemaState *state, const Expression *expr);

unsigned char analyse_data_type(SemaState *state, DataType *d_type, const Expression *expr) {
  if (d_type->d_kind == D_ARRAY) {
    d_type->d_union.a_type.length = get_array_length(state, expr);

    if (!state->requires_array_type) {
      state->requires_array_type = true;
    }
  } else if (d_type->d_kind == D_STRING) {
    d_type->d_union.str_type.length = get_array_length(state, expr);

    if (!state->requires_array_type) {
      state->requires_array_type = true;
    }
  } else if (d_type->d_kind == D_STRUCT) {
    const StructType *struct_type = &d_type->d_union.s_type;
    const TypeDefinition *object_type = get_type_def(&state->program->type_defs, struct_type->name);
    if (object_type == NULL) {
      fprintf(stderr, "Undefined type: %s\n", struct_type->name);
      return 1;
    }
  } else if (d_type->d_kind == D_POINTER) {
    return analyse_data_type(state, d_type->d_union.ptr_type.element_type, expr);
  }
  return 0;
}

int64_t get_array_length(SemaState *state, const Expression *expr) {
  // TODO: For now we don't get the array length for compound expressions, should improve this in the future
  if (expr == NULL || expr->e_type == E_COMPOUND) {
    return -1;
  }

  const Terminal *term = &expr->e_union.term.item;
  // Set the array length based on the expression if we know the length at compile time, otherwise set to -1
  switch (term->t_type) {
  case TERM_ARRAY_LITERAL:
    const ArrayLiteral *array_lit = &term->t_union.array_literal;
    return array_lit->items.count;
  case TERM_IDENTIFIER:
    const Identifier *ident = get_identifier(state, term->t_union.ident_key.name);
    if (ident->d_type.d_kind == D_ARRAY) {
      return ident->d_type.d_union.a_type.length;
    } else if (ident->d_type.d_kind == D_STRING) {
      return ident->d_type.d_union.str_type.length;
    }
    assert(false);
  case TERM_STRING_LITERAL:
    const StringLiteral *string_lit = &term->t_union.string_literal;
    return strlen(string_lit->str);
  default:
    return -1;
  }
}
