#ifndef _LLVM_UTILS_H_
#define _LLVM_UTILS_H_

#include "parsing/type.h"
#include "llvm/llvm.h"

/**
 * load_identifier will return the Identifer matching the provided IdentifierKey
 * Finds ValueRef which has matching name and scope as requested identifier
 * @param identifiers - The dynamic array of Identifiers which contain all defined values
 * @param ident_key   - The identifier we want to load
 * @return            - The ValueRef representation of the identifier - NULL if not found
 */
const Identifier *load_identifier(const Identifiers *identifiers, const IdentifierKey *ident_key);

/**
 * load_function will return the Function struct which matches the provided identifier string
 * Will first look through user defined functions, and then check external functions
 * @param funcs      - The dynamic array of funcs which contain all defined functions
 * @param libc_funcs - The dynamic array of libc funcs which will be used as a fallback
 * @param identifier - The identifier of the function we want to load
 * @return             The matched function - NULL if not found
 */
Function *load_function(const Functions *funcs, const Functions *libc_funcs, const char *identifier);

/**
 * load_type_definition will return the TypeDefinitionRef which matches the provided identifier string
 * @param type_refs  - The dynamic array of type references which contain all type defs
 * @param identifier - The identifier of the type definition we want to load
 * @return             The TypeDefinitionRef representation of the type def - NULL if not found
 */
const TypeDefinitionRef *load_type_definition(const TypeDefinitionRefs *type_refs, const char *identifier);

/**
 * Gets the LLVM Type associated with a provided DataType
 * @param state  - The current IR state
 * @param d_type - The data type we are wanting the representation of
 * @return       - The LLVMTypeRef of the provided d_type
 */
LLVMTypeRef get_type(IRState *state, const DataType *d_type);

#endif // _LLVM_UTILS_H_
