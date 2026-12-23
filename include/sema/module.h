#ifndef _SEMA_MODULE_H_
#define _SEMA_MODULE_H_

#include "parsing/type.h"
#include <stdlib.h>

typedef struct {
  const void **elements;
  size_t count;
  size_t capacity;
} Scopes;

typedef struct {
  const Module *module;
  Scopes scopes;
  bool requires_array_type;
} SemaState;

unsigned char analyse_module(Module *module);

/**
 * sort_modules will determine the order that list of modules should be analysed in
 * This will be based on the module dependencies, ensuring that dependencies are analysed first
 * Will sort the list in place
 *
 * @param modules     - The unsorted list of modules resulting from parsing input files
 * @param num_modules - The number of modules in the array
 * @return            - 0 on success, 1 on failure
 */
unsigned char sort_modules(Module *modules, size_t num_modules);

unsigned char analyse_block(SemaState *state, Block *block, const DataType *func_type);

void free_sema_state(SemaState *state);

#endif // _SEMA_MODULE_H_
