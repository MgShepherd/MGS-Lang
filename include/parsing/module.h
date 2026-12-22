#ifndef _PARSING_MODULE_H_
#define _PARSING_MODULE_H_

#include "lexer.h"
#include "parsing/type.h"

/**
 * module_init will setup the module so that it can be used
 * Must by called before attempting to parse module
 * This will set all module data to NULL as a default value
 *
 * @param module - The module to initialise
 */
void module_init(Module *module);

/*
 * parse_module will convert the filled tokens into a module Syntax Tree
 * Will output result into the module argument - will overwrite any existing data
 * Allocates module on the heap so will need to be freed - use module_free for this
 * Note: Created module stores pointers to tokens, so tokens should not be freed until module can also be freed
 */
unsigned char parse_module(Module *module, const Tokens *tokens);

/*
 * Frees the memory associated with a module
 */
void module_free(Module *module);

#endif // _PARSING_MODULE_H_
