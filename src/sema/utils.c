#include "sema/utils.h"

#include "parsing/type.h"
#include <assert.h>
#include <limits.h>
#include <stdio.h>
#include <string.h>

const Identifier *get_identifier(const SemaState *state, const char *name) {
  for (size_t i = 0; i < state->module->identifiers.count; i++) {
    Identifier *current = &state->module->identifiers.elements[i];
    if (strcmp(current->name, name) != 0) {
      continue;
    }

    if (!is_identifier_in_scope(&state->scopes, current)) {
      continue;
    }

    return current;
  }
  return NULL;
}

const Module *get_module(const Includes *includes, const char *name) {
  for (size_t i = 0; i < includes->count; i++) {
    if (strcmp(includes->elements[i].module_name, name) == 0) {
      return includes->elements[i].module_ref;
    }
  }

  return NULL;
}

const Function *get_function(const Functions *functions, const char *name) {
  for (size_t i = 0; i < functions->count; i++) {
    if (strcmp(functions->elements[i].name, name) == 0) {
      return &functions->elements[i];
    }
  }
  return NULL;
}

const TypeDefinition *get_type_def(const TypeDefinitions *type_defs, const char *name) {
  for (size_t i = 0; i < type_defs->count; i++) {
    assert(type_defs->elements[i].td_kind == TD_STRUCT);
    const StructDefinition *struct_def = &type_defs->elements[i].td_union.s_def;
    if (strcmp(struct_def->name, name) == 0) {
      return &type_defs->elements[i];
    }
  }
  return NULL;
}

bool is_identifier_in_scope(const Scopes *scopes, const Identifier *identifier) {
  for (size_t i = 0; i < scopes->count; i++) {
    if (scopes->elements[i] == identifier->scope) {
      return true;
    }
  }
  return false;
}

bool is_integer_type(const DataType *d_type) {
  assert(d_type->d_kind != D_NONE);

  if (d_type->d_kind != D_PRIMITIVE) {
    return false;
  }

  switch (d_type->d_union.p_type) {
  case P_I32:
  case P_I64:
  case P_I8:
  case P_I16:
  case P_U32:
  case P_U64:
  case P_U8:
  case P_U16:
    return true;
  default:
    return false;
  }
}

char *numeric_tok_to_str(const Token *tok, bool is_negative) {
  assert(tok->item != NULL);
  const size_t input_len = strlen(tok->item);
  char *num_buf = malloc(sizeof(char) * (input_len + 2));
  char sign = is_negative ? '-' : '+';
  if (snprintf(num_buf, input_len + 2, "%c%s", sign, tok->item) < 0) {
    fprintf(stderr, "Failed to write numerical value to string buffer\n");
    return NULL;
  }

  return num_buf;
}

bool is_void_type(const DataType *d_type) {
  if (d_type->d_kind == D_PRIMITIVE) {
    return d_type->d_union.p_type == P_VOID;
  }

  return false;
}
