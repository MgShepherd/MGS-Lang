#ifndef _LLVM_H_
#define _LLVM_H_

#include "parsing/type.h"
#include "llvm/type_definition.h"
#include <llvm-c/Core.h>

struct IRState {
  LLVMContextRef context;
  LLVMModuleRef llvm_module;
  LLVMBuilderRef builder;
  LLVMValueRef current_func;
  const Module *module;
  Functions external_funcs;
  TypeDefinitionRefs type_refs;
};

/*
 * module_to_object_file takes a built module AST and will generate a native obj file via LLVM
 * Generated obj will be output to provided file name
 * llvm_debug argument used to output the generated IR code to stdout
 * All LLVM state is cleaned up as part of this function, no additional cleanup neccessary
 * Returns 0 on success, 1 on error
 */
unsigned char module_to_object_file(const Module *module, const char *module_name, const char *file_name,
                                    bool llvm_debug);

#endif // _LLVM_H_
