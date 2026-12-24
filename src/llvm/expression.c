#include "parsing/data_type.h"
#include "parsing/expression.h"
#include "parsing/type.h"
#include "sema/utils.h"
#include "llvm-c/Core.h"
#include "llvm-c/Types.h"
#include "llvm/expression.h"
#include "llvm/gep.h"
#include "llvm/type_definition.h"
#include "llvm/utils.h"
#include <assert.h>
#include <stdio.h>
#include <string.h>

#define EIGHT_BITS_IN_BYTES 1
#define SIXTEEN_BITS_IN_BYTES 2
#define THIRTY_TWO_BITS_IN_BYTES 4
#define SIXTY_FOUR_BITS_IN_BYTES 8
#define BITS_PER_BYTE 8

LLVMValueRef build_terminal_expr(IRState *state, const TerminalExpr *term, const LLVMTypeRef d_type, bool store,
                                 bool is_comptime);
LLVMValueRef build_compound_expr(IRState *state, const CompoundExpr *comp, const LLVMTypeRef d_type, bool store,
                                 bool is_comptime);
LLVMValueRef build_unary_expr(IRState *state, const UnaryExpr *unary, const LLVMTypeRef d_type, bool store);
LLVMValueRef build_func_call(IRState *state, const FunctionCall *func_call, const LLVMTypeRef d_type, bool store);

LLVMValueRef build_identifier(const IRState *state, const IdentifierKey *ident_key, const LLVMTypeRef d_type,
                              bool store);
LLVMValueRef build_primitive_literal(const IRState *state, const PrimitiveLiteral *primitive_lit,
                                     const LLVMTypeRef d_type, bool store);
LLVMValueRef build_struct_literal(IRState *state, const StructLiteral *struct_lit, bool store, bool is_comptime);
LLVMValueRef build_struct_access(IRState *state, const StructAccess *struct_access, bool store);
LLVMValueRef build_array_literal(IRState *state, const ArrayLiteral *array_lit, bool store, bool is_comptime);
LLVMValueRef build_string_literal(IRState *state, const StringLiteral *string_lit, bool store);
LLVMValueRef build_array_access(IRState *state, const ArrayAccess *array_access, bool store);
LLVMValueRef build_module_access(IRState *state, const ModuleAccess *module_access, const LLVMTypeRef d_type,
                                 bool store);

void build_comptime_array_literal(IRState *state, const ArrayLiteral *array_lit, LLVMTypeRef array_type,
                                  LLVMTypeRef element_type, LLVMValueRef out_ptr);
void build_non_comptime_array_literal(IRState *state, const ArrayLiteral *array_lit, LLVMTypeRef element_type,
                                      LLVMValueRef out_ptr);
void build_comptime_struct_literal(IRState *state, const StructLiteral *struct_lit, LLVMTypeRef struct_type,
                                   const TypeDefinitionRef *type_def, LLVMValueRef out_ptr);
void build_non_comptime_struct_literal(IRState *state, const StructLiteral *struct_lit, LLVMTypeRef struct_type,
                                       const TypeDefinitionRef *type_def, LLVMValueRef out_ptr);

LLVMValueRef build_reference(IRState *state, const UnaryExpr *unary, const LLVMTypeRef d_type, bool store);
LLVMValueRef build_dereference(IRState *state, const UnaryExpr *unary, const LLVMTypeRef d_type, bool store);

// TODO: Is there a better name for this (and the sema version)
LLVMValueRef build_func_call_internal(IRState *state, const Function *func, const FunctionCall *func_call,
                                      const LLVMTypeRef d_type, bool store);

int get_type_num_bytes(const DataType *d_type);

LLVMValueRef build_expression(IRState *state, const Expression *expr, const LLVMTypeRef d_type, bool store) {
  switch (expr->e_type) {
  case E_TERMINAL:
    return build_terminal_expr(state, &expr->e_union.term, d_type, store, expr->is_comptime);
  case E_UNARY:
    return build_unary_expr(state, &expr->e_union.unary, d_type, store);
  case E_COMPOUND:
    return build_compound_expr(state, &expr->e_union.comp, d_type, store, expr->is_comptime);
  default:
    assert(false);
  }
}

LLVMValueRef build_terminal_expr(IRState *state, const TerminalExpr *term, const LLVMTypeRef d_type, bool store,
                                 bool is_comptime) {
  LLVMValueRef result = NULL;
  switch (term->item.t_type) {
  case TERM_IDENTIFIER:
    result = build_identifier(state, &term->item.t_union.ident_key, d_type, store);
    break;
  case TERM_PRIMITIVE_LITERAL:
    result = build_primitive_literal(state, &term->item.t_union.primitive_literal, d_type, store);
    break;
  case TERM_FUNC_CALL:
    result = build_func_call(state, &term->item.t_union.func_call, d_type, store);
    break;
  case TERM_STRUCT_LITERAL:
    result = build_struct_literal(state, &term->item.t_union.struct_literal, store, is_comptime);
    break;
  case TERM_ARRAY_LITERAL:
    result = build_array_literal(state, &term->item.t_union.array_literal, store, is_comptime);
    break;
  case TERM_ARRAY_ACCESS:
    result = build_array_access(state, &term->item.t_union.array_access, store);
    break;
  case TERM_STRUCT_ACCESS:
    result = build_struct_access(state, &term->item.t_union.struct_access, store);
    break;
  case TERM_STRING_LITERAL:
    result = build_string_literal(state, &term->item.t_union.string_literal, store);
    break;
  case TERM_MODULE_ACCESS:
    result = build_module_access(state, &term->item.t_union.module_access, d_type, store);
    break;
  default:
    assert(false);
  }

  if (term->sign != NULL && term->sign->t_type == T_MINUS) {
    char *term_name = get_terminal_name(&term->item);
    if (store) {
      LLVMValueRef loaded = LLVMBuildLoad2(state->builder, d_type, result, "load_negate");
      LLVMValueRef negated = LLVMBuildNeg(state->builder, loaded, term_name);
      LLVMBuildStore(state->builder, negated, result);
    } else {
      result = LLVMBuildNeg(state->builder, result, term_name);
    }
    free(term_name);
  }

  return result;
}

LLVMValueRef build_unary_expr(IRState *state, const UnaryExpr *unary, const LLVMTypeRef d_type, bool store) {
  if (unary->op == O_REFERENCE) {
    return build_reference(state, unary, d_type, store);
  } else if (unary->op == O_DEREFERENCE) {
    return build_dereference(state, unary, d_type, store);
  }

  assert(false);
}

LLVMValueRef build_compound_expr(IRState *state, const CompoundExpr *comp, const LLVMTypeRef d_type, bool store,
                                 bool is_comptime) {
  assert(comp != NULL && comp->op != O_NONE);

  LLVMTypeRef term_type = d_type;
  // TODO: We need to revisit boolean chained expressions as they may not work anymore
  if (term_type == LLVMInt1TypeInContext(state->context)) {
    term_type = LLVMInt32TypeInContext(state->context);
  }

  LLVMValueRef lhs = build_terminal_expr(state, &comp->lhs, term_type, false, is_comptime);

  LLVMValueRef rhs;
  if (comp->rhs->e_type == E_TERMINAL) {
    rhs = build_terminal_expr(state, &comp->rhs->e_union.term, term_type, false, is_comptime);
  } else {
    rhs = build_compound_expr(state, &comp->rhs->e_union.comp, term_type, false, is_comptime);
  }

  LLVMValueRef result;
  switch (comp->op) {
  case O_PLUS:
    result = LLVMBuildAdd(state->builder, lhs, rhs, "ADD");
    break;
  case O_MINUS:
    result = LLVMBuildSub(state->builder, lhs, rhs, "SUB");
    break;
  case O_LT:
    result = LLVMBuildICmp(state->builder, LLVMIntSLT, lhs, rhs, "LT");
    break;
  case O_GT:
    result = LLVMBuildICmp(state->builder, LLVMIntSGT, lhs, rhs, "GT");
    break;
  case O_LTE:
    result = LLVMBuildICmp(state->builder, LLVMIntSLE, lhs, rhs, "LTE");
    break;
  case O_GTE:
    result = LLVMBuildICmp(state->builder, LLVMIntSGE, lhs, rhs, "GTE");
    break;
  default:
    assert(false);
  }

  if (!store) {
    return result;
  }

  LLVMValueRef ptr = LLVMBuildAlloca(state->builder, d_type, "alloc_comp");
  LLVMBuildStore(state->builder, result, ptr);
  return ptr;
}

LLVMValueRef build_primitive_literal(const IRState *state, const PrimitiveLiteral *primitive_lit,
                                     const LLVMTypeRef p_type, bool store) {
  assert(primitive_lit->d_type->d_kind == D_PRIMITIVE);

  LLVMValueRef lit;
  switch (primitive_lit->d_type->d_union.p_type) {
  case P_I8:
    lit = LLVMConstInt(p_type, primitive_lit->l_union.i8, false);
    break;
  case P_U8:
    lit = LLVMConstInt(p_type, primitive_lit->l_union.u8, false);
    break;
  case P_CHAR:
    lit = LLVMConstInt(p_type, primitive_lit->l_union.chr, false);
    break;
  case P_I16:
    lit = LLVMConstInt(p_type, primitive_lit->l_union.i16, false);
    break;
  case P_U16:
    lit = LLVMConstInt(p_type, primitive_lit->l_union.u16, false);
    break;
  case P_I32:
    lit = LLVMConstInt(p_type, primitive_lit->l_union.i32, false);
    break;
  case P_U32:
    lit = LLVMConstInt(p_type, primitive_lit->l_union.u32, false);
    break;
  case P_I64:
    lit = LLVMConstInt(p_type, primitive_lit->l_union.i64, false);
    break;
  case P_U64:
    lit = LLVMConstInt(p_type, primitive_lit->l_union.u64, false);
    break;
  case P_BOOL:
    lit = LLVMConstInt(p_type, primitive_lit->l_union.b, false);
    break;
  default:
    assert(false);
  }

  if (!store) {
    return lit;
  }

  LLVMValueRef ptr = LLVMBuildAlloca(state->builder, p_type, "lit_alloc");
  LLVMBuildStore(state->builder, lit, ptr);
  return ptr;
}

LLVMValueRef build_identifier(const IRState *state, const IdentifierKey *ident_key, const LLVMTypeRef d_type,
                              bool store) {
  const Identifier *ident = load_identifier(&state->module->identifiers, ident_key);
  assert(ident != NULL && ident->ptr != NULL);

  const LLVMValueRef loaded = LLVMBuildLoad2(state->builder, d_type, ident->ptr, ident->name);

  if (!store) {
    return loaded;
  }

  LLVMValueRef ptr = LLVMBuildAlloca(state->builder, d_type, "alloc_ident");
  LLVMBuildStore(state->builder, loaded, ptr);
  return ptr;
}

LLVMValueRef build_func_call(IRState *state, const FunctionCall *func_call, const LLVMTypeRef d_type, bool store) {
  const Function *func = load_function(&state->module->functions, &state->libc_funcs, func_call->name);
  assert(func != NULL);

  return build_func_call_internal(state, func, func_call, d_type, store);
}

LLVMValueRef build_struct_literal(IRState *state, const StructLiteral *struct_lit, bool store, bool is_comptime) {
  assert(struct_lit->d_type->d_kind == D_STRUCT);

  const LLVMTypeRef struct_type = get_type(state, struct_lit->d_type);
  const TypeDefinitionRef *type_def = load_type_definition(&state->type_refs, struct_lit->d_type->d_union.s_type.name);
  assert(struct_lit->field_assignments.count == type_def->num_fields);

  LLVMValueRef ptr = LLVMBuildAlloca(state->builder, struct_type, "alloc_struct");

  if (is_comptime) {
    build_comptime_struct_literal(state, struct_lit, struct_type, type_def, ptr);
  } else {
    build_non_comptime_struct_literal(state, struct_lit, struct_type, type_def, ptr);
  }

  if (store) {
    return ptr;
  }

  return LLVMBuildLoad2(state->builder, struct_type, ptr, "load_struct");
}

LLVMValueRef build_array_literal(IRState *state, const ArrayLiteral *array_lit, bool store, bool is_comptime) {
  assert(array_lit->d_type->d_kind == D_ARRAY);

  const LLVMTypeRef array_struct_type = get_type(state, array_lit->d_type);
  const LLVMTypeRef array_element_type = get_type(state, array_lit->d_type->d_union.a_type.element_type);
  const LLVMTypeRef array_elements_type = LLVMArrayType2(array_element_type, array_lit->items.count);
  const LLVMValueRef num_elements = LLVMConstInt(LLVMInt32TypeInContext(state->context), array_lit->items.count, false);

  const TypeDefinitionRef *type_def = load_type_definition(&state->type_refs, ARRAY_TYPE_DEFINITION_NAME);
  assert(type_def->num_fields == NUM_ARRAY_TYPE_DEF_FIELDS);

  LLVMValueRef ptr = LLVMBuildAlloca(state->builder, array_struct_type, "alloc_array_struct");

  LLVMValueRef array_len_field =
      LLVMBuildStructGEP2(state->builder, array_struct_type, ptr, ARRAY_LENGTH_FIELD_IDX, "array_len_field");
  LLVMBuildStore(state->builder, num_elements, array_len_field);

  LLVMValueRef array_ptr_field =
      LLVMBuildStructGEP2(state->builder, array_struct_type, ptr, ARRAY_ELEMENTS_FIELD_IDX, "array_ptr_field");
  LLVMValueRef array_data = LLVMBuildAlloca(state->builder, array_elements_type, "array_elements");

  if (is_comptime) {
    build_comptime_array_literal(state, array_lit, array_elements_type, array_element_type, array_data);
  } else {
    build_non_comptime_array_literal(state, array_lit, array_element_type, array_data);
  }

  LLVMBuildStore(state->builder, array_data, array_ptr_field);

  if (store) {
    return ptr;
  }

  return LLVMBuildLoad2(state->builder, array_struct_type, ptr, "load_array");
}

LLVMValueRef build_string_literal(IRState *state, const StringLiteral *string_lit, bool store) {
  assert(string_lit->str != NULL && string_lit->d_type != NULL);
  const size_t str_len = strlen(string_lit->str);

  // TODO: Most of this array setup logic is the same as what we have in build_array_literal - can we combine?
  // Convert the string into an array of characters as part of the LLVM representation
  const LLVMTypeRef array_struct_type = get_type(state, string_lit->d_type);
  const LLVMTypeRef element_type = LLVMInt8TypeInContext(state->context);
  const LLVMTypeRef array_elements_type = LLVMArrayType2(element_type, str_len);
  const LLVMValueRef num_elements = LLVMConstInt(LLVMInt32TypeInContext(state->context), str_len, false);

  const TypeDefinitionRef *type_def = load_type_definition(&state->type_refs, ARRAY_TYPE_DEFINITION_NAME);
  assert(type_def->num_fields == NUM_ARRAY_TYPE_DEF_FIELDS);

  LLVMValueRef ptr = LLVMBuildAlloca(state->builder, array_struct_type, "alloc_str_array_struct");

  LLVMValueRef array_len_field =
      LLVMBuildStructGEP2(state->builder, array_struct_type, ptr, ARRAY_LENGTH_FIELD_IDX, "str_array_len_field");
  LLVMBuildStore(state->builder, num_elements, array_len_field);

  LLVMValueRef array_ptr_field =
      LLVMBuildStructGEP2(state->builder, array_struct_type, ptr, ARRAY_ELEMENTS_FIELD_IDX, "str_array_ptr_field");
  LLVMValueRef array_data = LLVMBuildAlloca(state->builder, array_elements_type, "str_array_elements");

  LLVMValueRef char_values[str_len];
  for (size_t i = 0; i < str_len; i++) {
    char_values[i] = LLVMConstInt(element_type, string_lit->str[i], false);
  }

  LLVMValueRef global = LLVMAddGlobal(state->llvm_module, array_elements_type, "global_str_array");
  LLVMValueRef global_array_data = LLVMConstArray2(element_type, char_values, str_len);
  LLVMSetGlobalConstant(global, true);
  LLVMSetInitializer(global, global_array_data);
  LLVMValueRef mem_size = LLVMConstInt(LLVMInt32TypeInContext(state->context), EIGHT_BITS_IN_BYTES * str_len, false);

  LLVMBuildMemCpy(state->builder, array_data, 0, global, 0, mem_size);

  LLVMBuildStore(state->builder, array_data, array_ptr_field);

  if (store) {
    return ptr;
  }

  return LLVMBuildLoad2(state->builder, array_struct_type, ptr, "load_str_array");

  return 0;
}

LLVMValueRef build_array_access(IRState *state, const ArrayAccess *array_access, bool store) {
  const LLVMTypeRef element_type = get_type(state, array_access->d_type);
  assert(element_type != NULL);

  const LLVMValueRef element_ptr = get_array_element_ptr(state, &array_access->ident_key, &array_access->idx, 1);
  const LLVMValueRef element_val = LLVMBuildLoad2(state->builder, element_type, element_ptr, "load_array_field");
  return element_val;

  if (!store) {
    return element_val;
  }

  LLVMValueRef ptr = LLVMBuildAlloca(state->builder, element_type, "access_ptr");
  LLVMBuildStore(state->builder, element_val, ptr);
  return ptr;
}

LLVMValueRef build_struct_access(IRState *state, const StructAccess *struct_access, bool store) {
  const Identifier *ident = load_identifier(&state->module->identifiers, &struct_access->ident_key);

  const TypeDefinitionRef *type_def = NULL;
  if (ident->d_type.d_kind == D_STRUCT || ident->d_type.d_kind == D_POINTER) {
    assert(struct_access->type_def != NULL && struct_access->type_def->td_kind == TD_STRUCT);
    const StructDefinition *struct_def = &struct_access->type_def->td_union.s_def;
    assert(struct_def != NULL);

    type_def = load_type_definition(&state->type_refs, struct_def->name);
  } else if (ident->d_type.d_kind == D_ARRAY || ident->d_type.d_kind == D_STRING) {
    type_def = load_type_definition(&state->type_refs, ARRAY_TYPE_DEFINITION_NAME);
  }
  assert(type_def != NULL);

  const LLVMTypeRef field_type = get_type(state, struct_access->d_type);
  assert(type_def != NULL && field_type != NULL);

  const LLVMValueRef element_ptr =
      get_element_ptr(state, &struct_access->ident_key, struct_access->field_idxs, struct_access->num_field_nestings);
  const LLVMValueRef element_val = LLVMBuildLoad2(state->builder, field_type, element_ptr, "load_struct_field");

  if (!store) {
    return element_val;
  }

  LLVMValueRef ptr = LLVMBuildAlloca(state->builder, field_type, "access_ptr");
  LLVMBuildStore(state->builder, element_val, ptr);
  return ptr;
}

LLVMValueRef build_module_access(IRState *state, const ModuleAccess *module_access, const LLVMTypeRef d_type,
                                 bool store) {
  const Module *module = get_module(&state->module->includes, module_access->module_name);
  assert(module != NULL);

  Function *func = load_function(&module->functions, &state->libc_funcs, module_access->function_call.name);
  assert(func != NULL);

  // We must update all the function types to be relevant to this context, not the initial module context
  LLVMTypeRef return_type = get_type(state, &func->return_type);

  for (size_t i = 0; i < func->parameters.count; i++) {
    func->param_types[i] = get_type(state, &func->parameters.elements[i].d_type);
  }
  func->func_type = LLVMFunctionType(return_type, func->param_types, func->parameters.count, false);
  func->ptr = LLVMAddFunction(state->llvm_module, func->name, func->func_type);

  LLVMValueRef result = build_func_call_internal(state, func, &module_access->function_call, d_type, store);
  return result;
}

void build_comptime_array_literal(IRState *state, const ArrayLiteral *array_lit, LLVMTypeRef array_type,
                                  LLVMTypeRef element_type, LLVMValueRef out_ptr) {
  LLVMValueRef values[array_lit->items.count];
  for (size_t i = 0; i < array_lit->items.count; i++) {
    values[i] = build_expression(state, &array_lit->items.elements[i], element_type, false);
  }
  LLVMValueRef global = LLVMAddGlobal(state->llvm_module, array_type, "global_array");
  LLVMValueRef array_data = LLVMConstArray2(element_type, values, array_lit->items.count);
  LLVMSetGlobalConstant(global, true);
  LLVMSetInitializer(global, array_data);
  const int type_size = get_type_num_bytes(array_lit->d_type->d_union.a_type.element_type);
  LLVMValueRef mem_size =
      LLVMConstInt(LLVMInt32TypeInContext(state->context), type_size * array_lit->items.count, false);

  LLVMBuildMemCpy(state->builder, out_ptr, 0, global, 0, mem_size);
}

void build_non_comptime_array_literal(IRState *state, const ArrayLiteral *array_lit, LLVMTypeRef element_type,
                                      LLVMValueRef out_ptr) {
  for (size_t i = 0; i < array_lit->items.count; i++) {
    Expression *current = &array_lit->items.elements[i];

    LLVMValueRef index = LLVMConstInt(LLVMInt32TypeInContext(state->context), i, false);
    LLVMValueRef item_ptr = LLVMBuildInBoundsGEP2(state->builder, element_type, out_ptr, &index, 1, "set_element");
    LLVMValueRef item_value = build_expression(state, current, element_type, false);
    LLVMBuildStore(state->builder, item_value, item_ptr);
  }
}

void build_comptime_struct_literal(IRState *state, const StructLiteral *struct_lit, LLVMTypeRef struct_type,
                                   const TypeDefinitionRef *type_def, LLVMValueRef out_ptr) {
  LLVMValueRef global = LLVMAddGlobal(state->llvm_module, struct_type, "global_struct");
  LLVMSetGlobalConstant(global, true);

  LLVMValueRef field_values[struct_lit->field_assignments.count];
  // TODO: Think there may be a better way to compute the struct size, should be done before LLVM
  int struct_size = 0;
  for (size_t i = 0; i < struct_lit->field_assignments.count; i++) {
    FieldAssignment *current = &struct_lit->field_assignments.elements[i];
    field_values[i] = build_expression(state, &current->expression, type_def->field_types[i], false);
    // TODO: This will currently break for nested structs - also should see if we need to do anything with alignment
    // when fields are of different sizes
    struct_size += LLVMGetIntTypeWidth(type_def->field_types[i]) / BITS_PER_BYTE;
  }
  LLVMValueRef const_struct = LLVMConstNamedStruct(struct_type, field_values, struct_lit->field_assignments.count);
  LLVMSetInitializer(global, const_struct);

  LLVMValueRef mem_size = LLVMConstInt(LLVMInt32TypeInContext(state->context), struct_size, false);
  LLVMBuildMemCpy(state->builder, out_ptr, 0, global, 0, mem_size);
}

void build_non_comptime_struct_literal(IRState *state, const StructLiteral *struct_lit, LLVMTypeRef struct_type,
                                       const TypeDefinitionRef *type_def, LLVMValueRef out_ptr) {
  for (size_t i = 0; i < struct_lit->field_assignments.count; i++) {
    FieldAssignment *current = &struct_lit->field_assignments.elements[i];

    LLVMValueRef field_ptr = LLVMBuildStructGEP2(state->builder, struct_type, out_ptr, i, current->name);
    LLVMValueRef field_result = build_expression(state, &current->expression, type_def->field_types[i], false);
    LLVMBuildStore(state->builder, field_result, field_ptr);
  }
}

// TODO: Rather than computing this as part of LLVM, the size should probably be part of the type itself
// There is also probably a much better way of writing this logic, but this works for now
int get_type_num_bytes(const DataType *d_type) {
  // TODO: We need to update this to be able to support nested array types
  assert(d_type->d_kind == D_PRIMITIVE);

  switch (d_type->d_union.p_type) {
    // TODO: Check for the bool case, I'm not sure if this logic is correct
  case P_BOOL:
  case P_I8:
  case P_U8:
  case P_CHAR:
    return EIGHT_BITS_IN_BYTES;
  case P_I16:
  case P_U16:
    return SIXTEEN_BITS_IN_BYTES;
  case P_I32:
  case P_U32:
    return THIRTY_TWO_BITS_IN_BYTES;
  case P_I64:
  case P_U64:
    return SIXTY_FOUR_BITS_IN_BYTES;
  default:
    assert(false);
  }
}

LLVMValueRef build_reference(IRState *state, const UnaryExpr *unary, const LLVMTypeRef d_type, bool store) {
  LLVMValueRef access_ptr;

  switch (unary->term.item.t_type) {
  case TERM_IDENTIFIER:
    const Identifier *ident = load_identifier(&state->module->identifiers, &unary->term.item.t_union.ident_key);
    assert(ident->ptr != NULL);
    access_ptr = ident->ptr;
    break;
  case TERM_ARRAY_ACCESS:
    const ArrayAccess *arr_access = &unary->term.item.t_union.array_access;
    access_ptr = get_array_element_ptr(state, &arr_access->ident_key, &arr_access->idx, 1);
    break;
  case TERM_STRUCT_ACCESS:
    const StructAccess *struct_access = &unary->term.item.t_union.struct_access;
    access_ptr =
        get_element_ptr(state, &struct_access->ident_key, struct_access->field_idxs, struct_access->num_field_nestings);
    break;
  default:
    assert(false);
  }

  if (!store) {
    return access_ptr;
  }

  LLVMTypeRef ptr_type = LLVMPointerType(d_type, 0);
  LLVMValueRef ptr = LLVMBuildAlloca(state->builder, ptr_type, "ptr_alloc");
  LLVMBuildStore(state->builder, access_ptr, ptr);
  return ptr;
}

LLVMValueRef build_dereference(IRState *state, const UnaryExpr *unary, const LLVMTypeRef d_type, bool store) {
  assert(unary->term.item.t_type == TERM_IDENTIFIER);

  const Identifier *ident = load_identifier(&state->module->identifiers, &unary->term.item.t_union.ident_key);
  assert(ident->ptr != NULL || ident->d_type.d_kind == D_POINTER);

  LLVMTypeRef element_type = get_type(state, ident->d_type.d_union.ptr_type.element_type);
  LLVMTypeRef ptr_type = LLVMPointerType(element_type, 0);
  LLVMValueRef pointer_val = LLVMBuildLoad2(state->builder, ptr_type, ident->ptr, "get_pointer");
  LLVMValueRef dereferenced = LLVMBuildLoad2(state->builder, element_type, pointer_val, "deref_pointer");

  if (!store) {
    return dereferenced;
  }

  LLVMValueRef new_mem_location = LLVMBuildAlloca(state->builder, d_type, "new_mem_location");
  LLVMBuildStore(state->builder, dereferenced, new_mem_location);
  return new_mem_location;
}

LLVMValueRef build_func_call_internal(IRState *state, const Function *func, const FunctionCall *func_call,
                                      const LLVMTypeRef d_type, bool store) {
  LLVMValueRef params[func->parameters.count];
  for (size_t i = 0; i < func->parameters.count; i++) {
    params[i] = build_expression(state, &func_call->parameters.elements[i], func->param_types[i], false);
  }

  const char *name = func_call->name;
  LLVMValueRef func_result;
  if (d_type != LLVMVoidTypeInContext(state->context)) {
    func_result = LLVMBuildCall2(state->builder, func->func_type, func->ptr, params, func->parameters.count, name);
  } else {
    // Void functions cannot have a name assignment since they don't return a value
    func_result = LLVMBuildCall2(state->builder, func->func_type, func->ptr, params, func->parameters.count, "");
  }

  if (!store) {
    return func_result;
  }

  LLVMValueRef ptr = LLVMBuildAlloca(state->builder, d_type, "alloc_func");
  LLVMBuildStore(state->builder, func_result, ptr);
  return ptr;
}
