#include "parsing/data_type.h"
#include "lexer.h"
#include "parsing/type.h"
#include "parsing/utils.h"

#include <assert.h>
#include <stdio.h>
#include <string.h>

unsigned char parse_primitive(PrimitiveType *primitive_type, ParseState *state);
unsigned char parse_struct(StructType *struct_type, ParseState *state);
unsigned char parse_array(ArrayType *array_type, ParseState *state);
unsigned char parse_pointer(PointerType *ptr_type, ParseState *state);
unsigned char parse_string(ArrayType *array_type, ParseState *state);

unsigned char parse_data_type(DataType *data_type, ParseState *state) {
  data_type->d_kind = D_NONE;
  if (state->idx >= state->tokens->count) {
    fprintf(stderr, "Failed to parse data type as reached end of input\n");
    return 1;
  }

  // TODO: Check support for variable pointer type - does this work as expected
  data_type->variable = expect_next(T_VAR, state) != NULL;

  const TokenType next = peek_index(state->tokens, state->idx);
  if (tok_to_primitive_type(next)) {
    data_type->d_kind = D_PRIMITIVE;
    if (parse_primitive(&data_type->d_union.p_type, state) != 0) {
      return 1;
    }
  } else if (next == T_IDENTIFIER) {
    data_type->d_kind = D_STRUCT;
    if (parse_struct(&data_type->d_union.s_type, state) != 0) {
      return 1;
    }
  } else if (next == T_LEFT_SQUARE) {
    data_type->d_kind = D_ARRAY;
    if (parse_array(&data_type->d_union.a_type, state) != 0) {
      return 1;
    }
  } else if (next == T_STRING) {
    // Strings are just a thin wrapper around a const char array, so have array type
    data_type->d_kind = D_ARRAY;
    if (parse_string(&data_type->d_union.a_type, state) != 0) {
      return 1;
    }
  } else if (next == T_STAR) {
    data_type->d_kind = D_POINTER;
    if (parse_pointer(&data_type->d_union.ptr_type, state) != 0) {
      return 1;
    }
  } else {
    fprintf(stderr, "Token type %s cannot be converted to data type\n", t_type_to_string(next));
    return 1;
  }

  return 0;
}

// TODO: Need to fix this so that we are properly logging non-primitive data types
const char *d_type_to_string(const DataType *data_type) {
  assert(data_type->d_kind != D_NONE);

  switch (data_type->d_kind) {
  case D_PRIMITIVE:
    return p_type_to_string(data_type->d_union.p_type);
  case D_ARRAY:
    return "ARRAY";
  case D_STRUCT:
    return "STRUCT";
  case D_POINTER:
    return "POINTER";
  default:
    assert(false);
  }
}

bool do_data_types_match(const DataType *d_type_1, const DataType *d_type_2) {
  if (d_type_1->d_kind != d_type_2->d_kind) {
    return false;
  }

  switch (d_type_1->d_kind) {
  case D_PRIMITIVE:
    return d_type_1->d_union.p_type == d_type_2->d_union.p_type;
  case D_STRUCT:
    const StructType *s1_type = &d_type_1->d_union.s_type;
    const StructType *s2_type = &d_type_2->d_union.s_type;
    return strcmp(s1_type->name, s2_type->name) == 0;
  case D_ARRAY:
    const ArrayType *a1_type = &d_type_1->d_union.a_type;
    const ArrayType *a2_type = &d_type_2->d_union.a_type;
    return do_data_types_match(a1_type->element_type, a2_type->element_type);
  case D_POINTER:
    const PointerType *ptr1_type = &d_type_1->d_union.ptr_type;
    const PointerType *ptr2_type = &d_type_2->d_union.ptr_type;
    return do_data_types_match(ptr1_type->element_type, ptr2_type->element_type);
  default:
    assert(false);
  }
}

void data_type_free(DataType *data_type) {
  switch (data_type->d_kind) {
  case D_ARRAY:
    const ArrayType *array_type = &data_type->d_union.a_type;
    if (array_type->element_type != NULL) {
      data_type_free(array_type->element_type);
      free(array_type->element_type);
    }
    break;
  case D_POINTER:
    const PointerType *pointer_type = &data_type->d_union.ptr_type;
    if (pointer_type->element_type != NULL) {
      data_type_free(pointer_type->element_type);
      free(pointer_type->element_type);
    }
  default:
    break;
  }
}

unsigned char parse_primitive(PrimitiveType *p_type, ParseState *state) {
  const TokenType next_type = state->tokens->elements[(state->idx)++].t_type;
  // TODO: For parse_primitive flow, we are calling tok_to_primitive_type twice for no reason, can we improve this
  *p_type = tok_to_primitive_type(next_type);
  if (p_type == P_NONE) {
    fprintf(stderr, "Failed to covert token type %s into primitive data type\n", t_type_to_string(next_type));
    return 1;
  }

  return 0;
}

unsigned char parse_struct(StructType *struct_type, ParseState *state) {
  const Token *ident_tok = expect_next(T_IDENTIFIER, state);
  if (ident_tok == NULL) {
    fprintf(stderr, "Expected struct identifier\n");
    return 1;
  }
  assert(ident_tok->item != NULL);
  struct_type->name = ident_tok->item;

  return 0;
}

unsigned char parse_array(ArrayType *array_type, ParseState *state) {
  // We can assert the next element since we have already checked this in the calling function
  assert(expect_next(T_LEFT_SQUARE, state) != NULL);

  if (expect_next(T_RIGHT_SQUARE, state) == NULL) {
    fprintf(stderr, "Expected ']' for array type");
    return 1;
  }

  array_type->element_type = malloc(sizeof(DataType));
  assert(array_type != NULL);

  if (parse_data_type(array_type->element_type, state) != 0) {
    fprintf(stderr, "Failed to parse element type for array\n");
    return 1;
  }

  return 0;
}

unsigned char parse_string(ArrayType *array_type, ParseState *state) {
  assert(expect_next(T_STRING, state) != NULL);

  array_type->element_type = malloc(sizeof(DataType));
  assert(array_type->element_type != NULL);

  array_type->element_type->d_kind = D_PRIMITIVE;
  array_type->element_type->d_union.p_type = P_CHAR;
  array_type->element_type->variable = false;

  return 0;
}

unsigned char parse_pointer(PointerType *ptr_type, ParseState *state) {
  assert(expect_next(T_STAR, state));

  ptr_type->element_type = malloc(sizeof(DataType));
  assert(ptr_type->element_type != NULL);

  return parse_data_type(ptr_type->element_type, state);
}
