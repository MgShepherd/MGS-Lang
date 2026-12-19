#include "parsing/program.h"

#include "parsing/function.h"
#include "parsing/type.h"
#include "parsing/type_definition.h"

#include "dynamic_array.h"
#include "lexer.h"
#include <assert.h>
#include <stdio.h>

#define NUM_VARIABLES_ESTIMATE 10
#define FUNCTION_ARRAY_LEN_FACTOR 0.1
#define USER_TYPES_ARRAY_LEN 10
#define WRITE_FUNC_NUM_PARAMETERS 3

/**
 * build_write_func will build the syscall write defintion to be used in mgs programs
 * This is only temporary until we have a proper standard library which can be used instead
 */
Function build_write_func(ParseState *state);

void program_init(Program *program) {
  program->identifiers.elements = NULL;
  program->type_defs.elements = NULL;
  program->functions.elements = NULL;
}

unsigned char parse_program(Program *program, const Tokens *tokens) {
  assert(tokens != NULL && tokens->count > 0);

  size_t capacity = tokens->count * FUNCTION_ARRAY_LEN_FACTOR;
  // Guard against getting 0 capacity when token input size is very small
  if (capacity == 0) {
    capacity = 1;
  }

  ParseState state = {
      .tokens = tokens,
      .idx = 0,
  };

  dyn_array_init(&program->functions, sizeof(Function), capacity);
  dyn_array_init(&program->type_defs, sizeof(TypeDefinition), USER_TYPES_ARRAY_LEN);
  dyn_array_init(&state.identifiers, sizeof(Identifier), NUM_VARIABLES_ESTIMATE);

  Function write_func = build_write_func(&state);
  dyn_array_insert(&program->functions, write_func);

  while (state.idx < tokens->count) {
    // idx + 2 should contain what type of construct this is (idx should be identifer, idx+1 should be ':')
    if (state.idx + 2 >= tokens->count) {
      fprintf(stderr, "Invalid global construct\n");
      return 1;
    }

    switch (tokens->elements[state.idx + 2].t_type) {
    case T_FUNCTION:
      Function func;
      if (parse_function(&func, &state) != 0) {
        fprintf(stderr, "Failed to parse function\n");
        return 1;
      }
      dyn_array_insert(&program->functions, func);
      break;
    case T_STRUCT:
      TypeDefinition type_def;
      if (parse_type_definition(&type_def, &state) != 0) {
        fprintf(stderr, "Failed to parse type definition\n");
        return 1;
      }
      dyn_array_insert(&program->type_defs, type_def);
      break;
    default:
      fprintf(stderr, "Unexpected token type: %s for global construct\n",
              t_type_to_string(tokens->elements[state.idx + 2].t_type));
      return 1;
    }
  }

  program->identifiers = state.identifiers;

  return 0;
}

void program_free(Program *program) {
  if (program == NULL) {
    return;
  }

  if (program->functions.elements != NULL) {
    for (size_t i = 0; i < program->functions.count; i++) {
      function_free(&program->functions.elements[i]);
    }
    dyn_array_free(&program->functions);
  }

  dyn_array_free(&program->type_defs);
  dyn_array_free(&program->identifiers);
}

Function build_write_func(ParseState *state) {
  Block empty_block = {.body = {.elements = NULL}};

  DataType write_return = {.d_kind = D_PRIMITIVE, .d_union = {.p_type = P_I64}};

  // add the write syscall
  Function write_func = {
      .name = "write",
      .return_type = write_return,
      .block = empty_block,
      .external = true,
  };

  dyn_array_init(&write_func.parameters, sizeof(Field), WRITE_FUNC_NUM_PARAMETERS);

  // TODO: This feels unoptimal that we have to create an identifer and a field here, is there a better approach for
  // this
  DataType fd_type = {.d_kind = D_PRIMITIVE, .d_union = {.p_type = P_I32}};
  Identifier fd_ident = {.name = "fd", .d_type = fd_type};
  dyn_array_insert(&state->identifiers, fd_ident);
  Field fd = {.name = "fd", .d_type = fd_type, .ident_idx = state->identifiers.count - 1};
  dyn_array_insert(&write_func.parameters, fd);

  DataType *buf_element_type = malloc(sizeof(DataType));
  buf_element_type->d_kind = D_PRIMITIVE;
  buf_element_type->variable = false;
  buf_element_type->d_union = (DataTypeUnion){.p_type = P_CHAR};

  DataType buf_type = {.d_kind = D_ARRAY, .d_union = {.a_type = {.element_type = buf_element_type}}};
  Identifier buf_ident = {.name = "buf", .d_type = buf_type};
  dyn_array_insert(&state->identifiers, buf_ident);
  Field buf = {.name = "buf", .d_type = buf_type, .ident_idx = state->identifiers.count - 1};
  dyn_array_insert(&write_func.parameters, buf);

  DataType count_type = {.d_kind = D_PRIMITIVE, .d_union = {.p_type = P_I32}};
  Identifier count_ident = {.name = "count", .d_type = count_type};
  dyn_array_insert(&state->identifiers, count_ident);
  Field count = {.name = "count", .d_type = count_type, .ident_idx = state->identifiers.count - 1};
  dyn_array_insert(&write_func.parameters, count);

  return write_func;
}
