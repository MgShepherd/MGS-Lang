#include "parsing/module.h"

#include "parsing/function.h"
#include "parsing/type_definition.h"

#include "dynamic_array.h"
#include "lexer.h"
#include "parsing/utils.h"
#include <assert.h>
#include <stdio.h>

#define NUM_VARIABLES_ESTIMATE 10
#define NUM_INCLUDES_ESTIMATE 5
#define FUNCTION_ARRAY_LEN_FACTOR 0.1
#define USER_TYPES_ARRAY_LEN 10
#define WRITE_FUNC_NUM_PARAMETERS 3

/**
 * build_write_function adds the external libc write function into the module
 * so that it can be used for producing output
 * This is temporary until we have built a bit more of a standard library
 */
Function build_write_function(ParseState *state);

unsigned char parse_include(Include *include, ParseState *state);
unsigned char parse_module_name(Module *module, ParseState *state);

void module_init(Module *module) {
  module->identifiers.elements = NULL;
  module->type_defs.elements = NULL;
  module->functions.elements = NULL;
  module->includes.elements = NULL;
}

unsigned char parse_module(Module *module) {
  assert(module->tokens.elements != NULL);

  size_t capacity = module->tokens.count * FUNCTION_ARRAY_LEN_FACTOR;
  // Guard against getting 0 capacity when token input size is very small
  if (capacity == 0) {
    capacity = 1;
  }

  ParseState state = {
      .tokens = &module->tokens,
      .idx = 0,
  };

  dyn_array_init(&module->functions, sizeof(Function), capacity);
  dyn_array_init(&module->type_defs, sizeof(TypeDefinition), USER_TYPES_ARRAY_LEN);
  dyn_array_init(&module->includes, sizeof(Include), NUM_INCLUDES_ESTIMATE);
  dyn_array_init(&state.identifiers, sizeof(Identifier), NUM_VARIABLES_ESTIMATE);

  dyn_array_insert(&module->functions, build_write_function(&state));

  if (parse_module_name(module, &state) != 0) {
    fprintf(stderr, "Failed to parse module name at start of module at file path %s\n", module->file_path);
    return 1;
  }

  while (state.idx < module->tokens.count) {
    // idx + 2 should contain what type of construct this is (idx should be identifer, idx+1 should be ':')
    if (state.idx + 2 >= module->tokens.count) {
      fprintf(stderr, "Invalid global construct\n");
      return 1;
    }

    if (module->tokens.elements[state.idx].t_type == T_INCLUDE) {
      Include include;
      if (parse_include(&include, &state) != 0) {
        fprintf(stderr, "Failed to parse include statement\n");
        return 1;
      }
      dyn_array_insert(&module->includes, include);
      continue;
    }

    switch (module->tokens.elements[state.idx + 2].t_type) {
    case T_FUNCTION:
      Function func;
      if (parse_function(&func, &state) != 0) {
        fprintf(stderr, "Failed to parse function\n");
        return 1;
      }
      dyn_array_insert(&module->functions, func);
      break;
    case T_STRUCT:
      TypeDefinition type_def;
      if (parse_type_definition(&type_def, &state) != 0) {
        fprintf(stderr, "Failed to parse type definition\n");
        return 1;
      }
      dyn_array_insert(&module->type_defs, type_def);
      break;
    default:
      fprintf(stderr, "Unexpected token type: %s for global construct\n",
              t_type_to_string(module->tokens.elements[state.idx + 2].t_type));
      return 1;
    }
  }

  module->identifiers = state.identifiers;

  return 0;
}

void module_free(Module *module) {
  if (module == NULL) {
    return;
  }

  if (module->name != NULL) {
    free(module->name);
  }

  if (module->functions.elements != NULL) {
    for (size_t i = 0; i < module->functions.count; i++) {
      function_free(&module->functions.elements[i]);
    }
    dyn_array_free(&module->functions);
  }

  dyn_array_free(&module->includes);
  dyn_array_free(&module->type_defs);
  dyn_array_free(&module->identifiers);
}

Function build_write_function(ParseState *state) {
  Block empty_block = {.body = {.elements = NULL}};

  DataType write_return = {.d_kind = D_PRIMITIVE, .d_union = {.p_type = P_I64}};

  Function write_func = {
      .name = "write",
      .return_type = write_return,
      .block = empty_block,
      .external = true,
  };

  dyn_array_init(&write_func.parameters, sizeof(Field), WRITE_FUNC_NUM_PARAMETERS);

  DataType fd_type = {.d_kind = D_PRIMITIVE, .d_union = {.p_type = P_I32}};
  Identifier fd_ident = {.name = "fd", .d_type = fd_type};
  dyn_array_insert(&state->identifiers, fd_ident);
  Field fd = {.name = "fd", .d_type = fd_type, .ident_idx = state->identifiers.count - 1};
  dyn_array_insert(&write_func.parameters, fd);

  DataType *buf_element_type = malloc(sizeof(DataType));
  buf_element_type->d_kind = D_PRIMITIVE;
  buf_element_type->variable = false;
  buf_element_type->d_union = (DataTypeUnion){.p_type = P_CHAR};

  DataType buf_type = {
      .d_kind = D_POINTER,
      .d_union = {.ptr_type = {.element_type = buf_element_type}},
  };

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

unsigned char parse_include(Include *include, ParseState *state) {
  const Token *include_tok = expect_next(T_INCLUDE, state);
  // This is already checked in the calling function so we can assert here
  assert(include_tok != NULL);

  const Token *module_name_tok = expect_next(T_STRING_LIT, state);
  if (module_name_tok == NULL) {
    fprintf(stderr, "Expected string literal for include statement\n");
    return 1;
  }
  assert(module_name_tok->item != NULL);
  include->module_name = module_name_tok->item;

  if (expect_next(T_SEMI, state) == NULL) {
    fprintf(stderr, "Expected ';' after include definition\n");
    return 1;
  }

  return 0;
}

unsigned char parse_module_name(Module *module, ParseState *state) {
  if (expect_next(T_MODULE, state) == NULL) {
    fprintf(stderr, "Expected module name definition\n");
    return 1;
  }

  const Token *module_name_tok = expect_next(T_STRING_LIT, state);
  if (module_name_tok == NULL) {
    fprintf(stderr, "Expected module name statement to provide a string literal name\n");
    return 1;
  }
  assert(module_name_tok->item != NULL);
  module->name = module_name_tok->item;

  if (expect_next(T_SEMI, state) == NULL) {
    fprintf(stderr, "Expected ';' after module definition\n");
    return 1;
  }

  return 0;
}
