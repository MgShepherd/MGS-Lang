#ifndef _SEMA_UTILS_H_
#define _SEMA_UTILS_H_

#include "sema/module.h"

#define number_in_range(val, min, max) (val >= min && val <= max)

/**
 * get_identifier will get any identifier with a matching name which is in the current scope
 * Will return NULL if no identifier can be found
 */
const Identifier *get_identifier(const SemaState *state, const char *name);

const Function *get_function(const Functions *functions, const char *name);

const Module *get_module(const Includes *includes, const char *name);

const TypeDefinition *get_type_def(const TypeDefinitions *type_defs, const char *name);

bool is_identifier_in_scope(const Scopes *scopes, const Identifier *identifier);

bool is_integer_type(const DataType *d_type);

/**
 * Converts a token containing a numerical value into the string representation of that number
 * Numerical value will have a leading '+' or '-' depending on is_negative
 * Allocates output string on the heap, so needs to be freed by the caller
 *
 * @param tok         - The token containing the numerical value
 * @param is_negative - Whether the numerical value stored in tok is positive or negative
 * @return The string representation of the token - if processing failed, NULL will be returned
 */
char *numeric_tok_to_str(const Token *tok, bool is_negative);

bool is_void_type(const DataType *d_type);

#endif // _SEMA_UTILS_H_
