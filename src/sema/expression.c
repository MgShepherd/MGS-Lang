#include "lexer.h"
#include "parsing/data_type.h"
#include "parsing/type.h"
#include "sema/expression.h"
#include "sema/terminal.h"
#include "sema/utils.h"
#include <assert.h>
#include <stdio.h>

unsigned char analyse_term_expression(SemaState *state, TerminalExpr *term, const DataType *expr_type);
unsigned char analyse_unary_expression(SemaState *state, UnaryExpr *unary, const DataType *expr_type);
unsigned char analyse_comp_expression(SemaState *state, CompoundExpr *comp, const DataType *expr_type);
unsigned char analyse_reference_unary(SemaState *state, UnaryExpr *unary, const DataType *expr_type);
unsigned char analyse_dereference_unary(SemaState *state, UnaryExpr *unary, const DataType *expr_type);
unsigned char analyse_operator_type(OperatorType op, const DataType *expr_type);
bool is_comptime(const Expression *expr);
bool is_reference_supported_for_terminal(const TerminalType t_type);
bool is_terminal_variable(const SemaState *state, const Terminal *term);

static const DataType I32_TYPE = {.d_kind = D_PRIMITIVE, .d_union = {.p_type = P_I32}};

unsigned char analyse_expression(SemaState *state, Expression *expr, const DataType *expr_type) {
  assert(expr->e_type != E_NONE);

  unsigned char result = 0;
  switch (expr->e_type) {
  case E_TERMINAL:
    result = analyse_term_expression(state, &expr->e_union.term, expr_type);
    break;
  case E_UNARY:
    result = analyse_unary_expression(state, &expr->e_union.unary, expr_type);
    break;
  case E_COMPOUND:
    result = analyse_comp_expression(state, &expr->e_union.comp, expr_type);
    break;
  default:
    assert(false);
  }
  expr->is_comptime = is_comptime(expr);

  return result;
}

unsigned char analyse_unary_expression(SemaState *state, UnaryExpr *unary, const DataType *expr_type) {
  assert(unary->op == O_REFERENCE || unary->op == O_DEREFERENCE);

  if (unary->op == O_REFERENCE) {
    return analyse_reference_unary(state, unary, expr_type);
  }

  return analyse_dereference_unary(state, unary, expr_type);
}

unsigned char analyse_term_expression(SemaState *state, TerminalExpr *term, const DataType *expr_type) {
  if (term->sign != NULL && !is_integer_type(expr_type)) {
    fprintf(stderr, "Invalid use of sign: %s, must only be used with integer values\n",
            t_type_to_string(term->sign->t_type));
    return 1;
  }

  switch (term->item.t_type) {
  case TERM_IDENTIFIER:
    return analyse_ident_key(state, &term->item.t_union.ident_key, expr_type);
  case TERM_PRIMITIVE_LITERAL:
    return analyse_primitive_literal(&term->item.t_union.primitive_literal, term->sign, expr_type);
  case TERM_FUNC_CALL:
    return analyse_func_call(state, &term->item.t_union.func_call, expr_type);
  case TERM_STRUCT_LITERAL:
    return analyse_struct_literal(state, &term->item.t_union.struct_literal, expr_type);
  case TERM_STRUCT_ACCESS:
    return analyse_struct_access(state, &term->item.t_union.struct_access, expr_type);
  case TERM_ARRAY_LITERAL:
    return analyse_array_literal(state, &term->item.t_union.array_literal, expr_type);
  case TERM_ARRAY_ACCESS:
    return analyse_array_access(state, &term->item.t_union.array_access, expr_type);
  case TERM_STRING_LITERAL:
    return analyse_string_literal(state, &term->item.t_union.string_literal, expr_type);
  case TERM_MODULE_ACCESS:
    return analyse_module_access(state, &term->item.t_union.module_access, expr_type);
  default:
    assert(false);
  }
}

unsigned char analyse_comp_expression(SemaState *state, CompoundExpr *comp, const DataType *expr_type) {
  // TODO: Check whether this needs updating now that we have multiple integer types
  const DataType *term_type = expr_type;
  if (expr_type->d_kind == D_PRIMITIVE && expr_type->d_union.p_type == P_BOOL) {
    term_type = &I32_TYPE;
  }

  unsigned char result = analyse_term_expression(state, &comp->lhs, term_type);
  if (result != 0) {
    return result;
  }

  result = analyse_operator_type(comp->op, expr_type);
  if (result != 0) {
    return result;
  }

  assert(comp->rhs->e_type != E_NONE);
  switch (comp->rhs->e_type) {
  case E_COMPOUND:
    return analyse_comp_expression(state, &comp->rhs->e_union.comp, expr_type);
  case E_TERMINAL:
    return analyse_term_expression(state, &comp->rhs->e_union.term, term_type);
  default:
    assert(false);
  }
}

unsigned char analyse_operator_type(OperatorType op, const DataType *expr_type) {
  static const OperatorType BOOL_OPS[] = {O_GT, O_LT, O_GTE, O_LTE};
  static const size_t BOOL_OPS_LEN = sizeof(BOOL_OPS) / sizeof(OperatorType);

  static const OperatorType INT_OPS[] = {O_MINUS, O_PLUS};
  static const size_t INT_OPS_LEN = sizeof(INT_OPS) / sizeof(OperatorType);

  assert(expr_type->d_kind == D_PRIMITIVE);

  if (expr_type->d_union.p_type == P_BOOL) {
    for (size_t i = 0; i < BOOL_OPS_LEN; i++) {
      if (BOOL_OPS[i] == op) {
        return 0;
      }
    }
  } else if (is_integer_type(expr_type)) {
    for (size_t i = 0; i < INT_OPS_LEN; i++) {
      if (INT_OPS[i] == op) {
        return 0;
      }
    }
  }

  fprintf(stderr, "Invalid operator type %s for expression type %s\n", o_type_to_string(op),
          d_type_to_string(expr_type));
  return 1;
}

unsigned char analyse_reference_unary(SemaState *state, UnaryExpr *unary, const DataType *expr_type) {
  if (!is_reference_supported_for_terminal(unary->term.item.t_type)) {
    fprintf(stderr, "Reference operation not supported for terminal type: %s\n",
            term_type_to_string(unary->term.item.t_type));
    return 1;
  }

  if (expr_type->d_kind != D_POINTER) {
    fprintf(stderr, "Attempted to use reference operation in non-pointer expression type: %s\n",
            d_type_to_string(expr_type));
    return 1;
  }

  const PointerType *ptr_type = &expr_type->d_union.ptr_type;
  if (analyse_term_expression(state, &unary->term, ptr_type->element_type) != 0) {
    fprintf(stderr, "Failed to analyse terminal expression as part of unary expression\n");
    return 1;
  }

  if (ptr_type->element_type->variable && !is_terminal_variable(state, &unary->term.item)) {
    fprintf(stderr, "Attempted to take variable reference to const identifier\n");
    return 1;
  }

  return 0;
}

unsigned char analyse_dereference_unary(SemaState *state, UnaryExpr *unary, const DataType *expr_type) {
  if (unary->term.item.t_type != TERM_IDENTIFIER) {
    fprintf(stderr, "Dereference operation only currently support for identifier types\n");
    return 1;
  }

  const char *ident_name = unary->term.item.t_union.ident_key.name;
  const Identifier *ident = get_identifier(state, ident_name);
  assert(ident != NULL);

  if (ident->d_type.d_kind != D_POINTER) {
    fprintf(stderr, "Attempted to deference non-pointer variable %s\n", ident_name);
    return 1;
  }

  const DataType *element_type = ident->d_type.d_union.ptr_type.element_type;
  if (!do_data_types_match(element_type, expr_type)) {
    fprintf(stderr, "Expected data type %s, but got %s\n", d_type_to_string(expr_type), d_type_to_string(element_type));
    return 1;
  }

  if (analyse_term_expression(state, &unary->term, &ident->d_type) != 0) {
    fprintf(stderr, "Failed to analyse terminal expression as part of unary expression\n");
    return 1;
  }

  return 0;
}

bool is_comptime(const Expression *expr) {
  if (expr->e_type != E_TERMINAL) {
    return false;
  }

  const TerminalExpr *term = &expr->e_union.term;
  switch (term->item.t_type) {
  case TERM_PRIMITIVE_LITERAL:
  case TERM_STRING_LITERAL:
    return true;
  case TERM_FUNC_CALL:
  case TERM_MODULE_ACCESS:
  case TERM_IDENTIFIER:
  case TERM_ARRAY_ACCESS:
  case TERM_STRUCT_ACCESS:
    return false;
  case TERM_STRUCT_LITERAL:
    const StructLiteral *struct_lit = &term->item.t_union.struct_literal;
    for (size_t i = 0; i < struct_lit->field_assignments.count; i++) {
      const Expression *field_expr = &struct_lit->field_assignments.elements[i].expression;

      // TODO: Currently, nested structs are not considered compile time, this should be updated
      if (field_expr->e_type != E_TERMINAL) {
        return false;
      }

      const TerminalExpr *term_expr = &field_expr->e_union.term;
      if (term_expr->item.t_type != TERM_PRIMITIVE_LITERAL) {
        return false;
      }
    }
    return true;
  case TERM_ARRAY_LITERAL:
    const ArrayLiteral *array_lit = &term->item.t_union.array_literal;
    for (size_t i = 0; i < array_lit->items.count; i++) {
      if (!is_comptime(&array_lit->items.elements[i])) {
        return false;
      }
      return true;
    }
  default:
    assert(false);
  }
}

bool is_reference_supported_for_terminal(const TerminalType t_type) {
  return t_type == TERM_IDENTIFIER || t_type == TERM_ARRAY_ACCESS || t_type == TERM_STRUCT_ACCESS;
}

bool is_terminal_variable(const SemaState *state, const Terminal *term) {
  switch (term->t_type) {
  case TERM_IDENTIFIER:
    const char *identifier_name = term->t_union.ident_key.name;
    const Identifier *ident = get_identifier(state, identifier_name);
    if (ident == NULL) {
      return false;
    }
    return ident->d_type.variable;
  case TERM_ARRAY_ACCESS:
    const ArrayAccess *arr_access = &term->t_union.array_access;
    return arr_access->variable;
  case TERM_STRUCT_ACCESS:
    const StructAccess *struct_access = &term->t_union.struct_access;
    return struct_access->variable;
  default:
    assert(false);
  }
}
