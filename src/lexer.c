#include "dynamic_array.h"
#include "lexer.h"
#include "utils.h"

#include <assert.h>
#include <ctype.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define TOKEN_ARRAY_LEN_FACTOR 1

unsigned char get_next_token(Token *tok, const char *input, size_t *i);
unsigned char process_next_token(Token *token, const char *input, size_t input_len, size_t *idx);
unsigned char process_word_token(Token *token, const char *input, size_t input_len, size_t *idx);
unsigned char process_character_token(Token *token, const char *input, size_t input_len, size_t *idx);
unsigned char process_number_token(Token *token, const char *input, size_t input_len, size_t *idx);
unsigned char process_symbol_token(Token *token, const char *input, size_t input_len, size_t *idx);
void process_comment(const char *input, size_t input_len, size_t *idx);

unsigned char process_string_token(Tokens *tokens, const char *input, size_t input_len, size_t *idx);

#define X(N)                                                                                                           \
  case N:                                                                                                              \
    return #N;

const char *t_type_to_string(TokenType t) {
  switch (t) {
    TOKEN_TYPES
  default:
    return "unknown";
  }
}
#undef X

typedef struct {
  const char *key;
  TokenType value;
} TokenMapping;

unsigned char lexer_process_tokens(Tokens *tokens, const char *data) {
  assert(data != NULL);

  tokens->elements = NULL;
  const size_t data_len = strlen(data);
  if (data_len == 0) {
    return 0;
  }

  size_t capacity = data_len * TOKEN_ARRAY_LEN_FACTOR;
  // Guard against getting 0 capacity when token input size is very small
  if (capacity == 0) {
    capacity = 1;
  }

  dyn_array_init(tokens, sizeof(Token), capacity);

  size_t idx = 0;
  while (idx < data_len) {
    while (idx < data_len && isspace(data[idx])) {
      idx += 1;
    }

    if (idx >= data_len) {
      break;
    }

    if (data[idx] == '/' && data[idx + 1] == '/') {
      idx += 2;
      process_comment(data, data_len, &idx);
      continue;
    }

    // Process strings as an array of character tokens
    if (data[idx] == '"') {
      if (process_string_token(tokens, data, data_len, &idx) != 0) {
        fprintf(stderr, "Failed to process string token starting from: %c\n", data[idx]);
        return 1;
      }
      continue;
    }

    Token tok;
    if (process_next_token(&tok, data, data_len, &idx) != 0) {
      fprintf(stderr, "Failed to process token starting from: %c\n", data[idx]);
      return 1;
    }

    if (tok.t_type == T_NONE) {
      continue;
    }

    dyn_array_insert(tokens, tok);
  }

  return 0;
}

unsigned char process_next_token(Token *token, const char *input, size_t input_len, size_t *idx) {
  assert(*idx < input_len);
  token->t_type = T_NONE;

  if (isalpha(input[*idx]) || input[*idx] == '_') {
    return process_word_token(token, input, input_len, idx);
  }

  if (isdigit(input[*idx])) {
    return process_number_token(token, input, input_len, idx);
  }

  if (input[*idx] == '\'') {
    return process_character_token(token, input, input_len, idx);
  }

  return process_symbol_token(token, input, input_len, idx);
}

unsigned char process_word_token(Token *token, const char *input, size_t input_len, size_t *idx) {
  static const TokenMapping keyword_mappings[] = {
      {.key = "func", .value = T_FUNCTION}, {.key = "return", .value = T_RETURN}, {.key = "var", .value = T_VAR},
      {.key = "i32", .value = T_I32},       {.key = "i64", .value = T_I64},       {.key = "i8", .value = T_I8},
      {.key = "i16", .value = T_I16},       {.key = "u8", .value = T_U8},         {.key = "u16", .value = T_U16},
      {.key = "u32", .value = T_U32},       {.key = "u64", .value = T_U64},       {.key = "bool", .value = T_BOOL},
      {.key = "char", .value = T_CHAR},     {.key = "string", .value = T_STRING}, {.key = "true", .value = T_TRUE},
      {.key = "false", .value = T_FALSE},   {.key = "if", .value = T_IF},         {.key = "else", .value = T_ELSE},
      {.key = "void", .value = T_VOID},     {.key = "struct", .value = T_STRUCT},
  };

  const size_t tok_start = *idx;
  *idx += 1;

  while (*idx < input_len && (isalnum(input[*idx]) || input[*idx] == '_')) {
    *idx += 1;
  }

  char *token_str = string_slice(input, tok_start, *idx);
  if (token_str == NULL) {
    return 1;
  }
  token->item = token_str;

  for (size_t i = 0; i < sizeof(keyword_mappings) / sizeof(TokenMapping); i++) {
    if (strcmp(keyword_mappings[i].key, token_str) == 0) {
      token->t_type = keyword_mappings[i].value;
      return 0;
    }
  }

  token->t_type = T_IDENTIFIER;
  return 0;
}

unsigned char process_number_token(Token *token, const char *input, size_t input_len, size_t *idx) {
  const size_t tok_start = *idx;
  *idx += 1;

  while (*idx < input_len && isdigit(input[*idx])) {
    *idx += 1;
  }

  char *token_str = string_slice(input, tok_start, *idx);
  if (token_str == NULL) {
    return 1;
  }
  token->item = token_str;
  token->t_type = T_NUMERIC_LIT;

  return 0;
}

unsigned char process_character_token(Token *token, const char *input, size_t input_len, size_t *idx) {
  assert(input[*idx] == '\'');
  *idx += 1;

  const char char_item = input[*idx];
  if (input_len <= *idx || !isascii(char_item)) {
    return 1;
  }
  *idx += 1;

  if (input_len <= *idx || input[*idx] != '\'') {
    return 1;
  }
  *idx += 1;

  char *char_output = malloc(sizeof(char) * 2);
  char_output[0] = char_item;
  char_output[1] = '\0';

  token->item = char_output;
  token->t_type = T_CHARACTER_LIT;

  return 0;
}

unsigned char process_string_token(Tokens *tokens, const char *input, size_t input_len, size_t *idx) {
  assert(input[*idx] == '"');
  *idx += 1;

  // Strings get processed as char arrays - so need to add leading and trailing square brackets to parse properly
  Token left_square_tok = {.t_type = T_LEFT_SQUARE, .item = NULL};
  dyn_array_insert(tokens, left_square_tok);

  bool first_item = true;
  while (*idx < input_len && input[*idx] != '"') {
    if (!first_item) {
      Token comma_tok = {.t_type = T_COMMA, .item = NULL};
      dyn_array_insert(tokens, comma_tok);
    } else {
      first_item = false;
    }

    if (!isascii(input[*idx])) {
      return 1;
    }

    // TODO: We currently allocate each character individually - could we group allocations here?
    char *char_item = malloc(sizeof(char) * 2);
    assert(char_item != NULL);
    char_item[0] = input[*idx];
    char_item[1] = '\0';

    Token character_tok = {.t_type = T_CHARACTER_LIT, .item = char_item};
    dyn_array_insert(tokens, character_tok);

    *idx += 1;
  }

  if (input[*idx] != '"') {
    return 1;
  }

  *idx += 1;

  Token right_square_tok = {.t_type = T_RIGHT_SQUARE, .item = NULL};
  dyn_array_insert(tokens, right_square_tok);

  return 0;
}

unsigned char process_symbol_token(Token *token, const char *input, size_t input_len, size_t *idx) {
  switch (input[*idx]) {
  case '-':
    if (*idx + 1 < input_len && input[*idx + 1] == '>') {
      *idx += 1;
      token->t_type = T_ARROW;
      break;
    }
    token->t_type = T_MINUS;
    break;
  case '<':
    if (*idx + 1 < input_len && input[*idx + 1] == '=') {
      *idx += 1;
      token->t_type = T_LTE;
      break;
    }
    token->t_type = T_LT;
    break;
  case '>':
    if (*idx + 1 < input_len && input[*idx + 1] == '=') {
      *idx += 1;
      token->t_type = T_GTE;
      break;
    }
    token->t_type = T_GT;
    break;
  case '(':
    token->t_type = T_LEFT_PAREN;
    break;
  case ')':
    token->t_type = T_RIGHT_PAREN;
    break;
  case '{':
    token->t_type = T_LEFT_CURLY;
    break;
  case '}':
    token->t_type = T_RIGHT_CURLY;
    break;
  case '[':
    token->t_type = T_LEFT_SQUARE;
    break;
  case ']':
    token->t_type = T_RIGHT_SQUARE;
    break;
  case '=':
    token->t_type = T_EQUALS;
    break;
  case ':':
    token->t_type = T_COLON;
    break;
  case '+':
    token->t_type = T_PLUS;
    break;
  case ';':
    token->t_type = T_SEMI;
    break;
  case ',':
    token->t_type = T_COMMA;
    break;
  case '.':
    token->t_type = T_DOT;
    break;
  case '*':
    token->t_type = T_STAR;
    break;
  case '&':
    token->t_type = T_AMPERSAND;
    break;
  default:
    fprintf(stderr, "Unknown symbol token: %c\n", input[*idx]);
    return 1;
  }

  token->item = NULL;
  *idx += 1;
  return 0;
}

void process_comment(const char *input, size_t input_len, size_t *idx) {
  while (*idx < input_len && input[*idx] != '\n') {
    *idx += 1;
  }
  *idx += 1;
}
