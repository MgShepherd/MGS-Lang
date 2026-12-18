#include "sema/statement.h"

#include "dynamic_array.h"
#include "parsing/type.h"
#include "sema/data_type.h"
#include "sema/expression.h"
#include "sema/terminal.h"
#include "sema/utils.h"

#include <assert.h>
#include <stdio.h>

unsigned char analyse_statement(SemaState *state, Statement *statement, const DataType *func_type);
unsigned char analyse_dec_statement(SemaState *state, DeclarationStatement *dec);
unsigned char analyse_assign_statement(SemaState *state, AssignmentStatement *assign);
unsigned char analyse_ret_statement(SemaState *state, ReturnStatement *ret, const DataType *func_type);
unsigned char analyse_if_block(SemaState *state, IfBlock *if_block, const DataType *func_type);
unsigned char analyse_if_branch(SemaState *state, IfBranch *if_branch, const DataType *func_type);
unsigned char analyse_void_statement(SemaState *state, VoidStatement *void_s);

unsigned char analyse_assign_output(SemaState *state, AssignmentOutput *assign_output);
unsigned char analyse_pointer_dereference(SemaState *state, PointerDereference *pointer_deref);

static const DataType BOOL_TYPE = {.d_kind = D_PRIMITIVE, .d_union = {.p_type = P_BOOL}};
static const DataType VOID_TYPE = {.d_kind = D_PRIMITIVE, .d_union = {.p_type = P_VOID}};

unsigned char analyse_statements(SemaState *state, Block *block, const DataType *func_type) {
  block->has_return = false;
  for (size_t i = 0; i < block->body.count; i++) {
    if (block->has_return) {
      fprintf(stderr, "Dead code after return statement\n");
      return 1;
    }

    if (analyse_statement(state, &block->body.elements[i], func_type) != 0) {
      return 1;
    }

    if (block->body.elements[i].s_type == S_RETURN) {
      block->has_return = true;
    }
  }
  return 0;
}

unsigned char analyse_statement(SemaState *state, Statement *statement, const DataType *func_type) {
  switch (statement->s_type) {
  case S_DECLARATION:
    return analyse_dec_statement(state, &statement->s_union.dec);
  case S_ASSIGNMENT:
    return analyse_assign_statement(state, &statement->s_union.assign);
  case S_RETURN:
    return analyse_ret_statement(state, &statement->s_union.ret, func_type);
  case S_IF:
    return analyse_if_block(state, &statement->s_union.if_block, func_type);
  case S_VOID:
    return analyse_void_statement(state, &statement->s_union.void_s);
  default:
    fprintf(stderr, "Unexpected statement type, should not be possible\n");
    assert(false);
  }
  return 0;
}

unsigned char analyse_dec_statement(SemaState *state, DeclarationStatement *dec) {
  assert(dec->d_type.d_kind != D_NONE);
  if (is_void_type(&dec->d_type)) {
    fprintf(stderr, "Cannot use void as datatype for variable\n");
    return 1;
  }

  if (analyse_data_type(state, &dec->d_type, &dec->expr) != 0) {
    fprintf(stderr, "Failed to analyse data type for declaration statement\n");
    return 1;
  }

  unsigned char result = analyse_expression(state, &dec->expr, &dec->d_type);
  if (result != 0) {
    return result;
  }

  Identifier *ident = &state->program->identifiers.elements[dec->ident_idx];
  if (get_identifier(state, ident->name) != NULL) {
    fprintf(stderr, "Variable %s shadows existing variable in scope\n", ident->name);
    return 1;
  }

  const void *current_scope = state->scopes.elements[state->scopes.count - 1];
  ident->scope = current_scope;
  // TODO: We shouldn't need both a d_type for the ident and statement - remove from statement?
  ident->d_type = dec->d_type;

  return 0;
}

unsigned char analyse_assign_statement(SemaState *state, AssignmentStatement *assign) {
  if (analyse_assign_output(state, &assign->a_output) != 0) {
    return 1;
  }

  return analyse_expression(state, &assign->expr, assign->a_output.d_type);
}

unsigned char analyse_ret_statement(SemaState *state, ReturnStatement *ret, const DataType *func_type) {
  ret->d_type = func_type;
  return analyse_expression(state, &ret->expr, ret->d_type);
}

unsigned char analyse_if_block(SemaState *state, IfBlock *if_block, const DataType *func_type) {
  dyn_array_insert(&state->scopes, &if_block->if_branch);
  unsigned char result = analyse_if_branch(state, &if_block->if_branch, func_type);
  if (result != 0) {
    return result;
  }
  dyn_array_pop(&state->scopes);

  for (size_t i = 0; i < if_block->else_if_branches.count; i++) {
    dyn_array_insert(&state->scopes, &if_block->else_if_branches.elements[i]);
    result = analyse_if_branch(state, &if_block->else_if_branches.elements[i], func_type);
    if (result != 0) {
      return result;
    }
    dyn_array_pop(&state->scopes);
  }

  if (if_block->else_branch.block.body.count > 0) {
    dyn_array_insert(&state->scopes, &if_block->else_branch.block.body);
    result = analyse_if_branch(state, &if_block->else_branch, func_type);
    if (result != 0) {
      return result;
    }
    dyn_array_pop(&state->scopes);
  }

  return 0;
}

unsigned char analyse_if_branch(SemaState *state, IfBranch *if_branch, const DataType *func_type) {
  unsigned char result;
  if (if_branch->expr.e_type != E_NONE) {
    result = analyse_expression(state, &if_branch->expr, &BOOL_TYPE);
    if (result != 0) {
      return result;
    }
  }

  return analyse_block(state, &if_branch->block, func_type);
}

unsigned char analyse_void_statement(SemaState *state, VoidStatement *void_s) {
  return analyse_expression(state, &void_s->expr, &VOID_TYPE);
}

unsigned char analyse_assign_output(SemaState *state, AssignmentOutput *assign_output) {
  Identifier *ident = NULL;
  switch (assign_output->a_type) {
  case A_POINTER_DEREFERENCE:
    PointerDereference *pointer_deref = &assign_output->a_union.pointer_deref;
    if (analyse_pointer_dereference(state, pointer_deref) != 0) {
      return 1;
    }

    DataType *updated_d_type = malloc(sizeof(DataType));
    assert(updated_d_type != NULL);
    *updated_d_type = *pointer_deref->element->d_type;
    updated_d_type->pointer = false;

    assign_output->d_type = updated_d_type;

    if (!pointer_deref->element->d_type->variable) {
      fprintf(stderr, "Attempted to modify constant: %s\n", ident->name);
      return 1;
    }
    break;
  case A_IDENTIFIER:
    IdentifierKey *ident_key = &assign_output->a_union.ident_key;
    ident = get_identifier(state, ident_key->name);

    if (ident == NULL) {
      fprintf(stderr, "Undefined variable: %s\n", ident_key->name);
      return 1;
    }

    ident_key->scope = ident->scope;
    assign_output->d_type = &ident->d_type;

    if (!ident->d_type.variable) {
      fprintf(stderr, "Attempted to modify constant: %s\n", ident->name);
      return 1;
    }
    break;
  case A_STRUCT_FIELD:
    StructAccess *struct_field = &assign_output->a_union.struct_field;
    if (analyse_struct_access(state, struct_field, NULL) != 0) {
      fprintf(stderr, "Failed to analyse struct field for assign_outputment statement\n");
      return 1;
    }

    assign_output->d_type = struct_field->d_type;

    if (!struct_field->variable) {
      fprintf(stderr, "Attempted to modify constant: %s\n", struct_field->ident_key.name);
      return 1;
    }
    break;
  case A_ARRAY_INDEX:
    ArrayAccess *array_access = &assign_output->a_union.array_index;
    if (analyse_array_access(state, array_access, NULL) != 0) {
      fprintf(stderr, "Failed to analyse array access for assign_outputment statement\n");
      return 1;
    }

    assign_output->d_type = array_access->d_type;

    if (!array_access->variable) {
      fprintf(stderr, "Attempted to modify element of constant array: %s\n", array_access->ident_key.name);
      return 1;
    }
    break;
  default:
    assert(false);
  }
  return 0;
}

unsigned char analyse_pointer_dereference(SemaState *state, PointerDereference *pointer_deref) {
  if (analyse_assign_output(state, pointer_deref->element) != 0) {
    return 1;
  }

  if (!pointer_deref->element->d_type->pointer) {
    fprintf(stderr, "Attempted to dereference non-pointer type\n");
    return 1;
  }

  return 0;
}
