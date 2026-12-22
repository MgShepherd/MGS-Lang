#ifndef _COMPILER_H_
#define _COMPILER_H_

#include "parsing/module.h"
#include <llvm-c/Core.h>

typedef struct {
  bool llvm_debug;
  const char *file_path;
  const char *object_file_path;
} CompilerInput;

/**
 * compile_module_to_object_file will take a compiled module and perform all llvm steps to generate a object
 * file
 *
 * @param module           - The compiled module to convert to object file
 * @param object_file_path - The location to write the generated object file to
 * @param llvm_debug       - Whether to output the generated LLVM module to stdout for debugging purposese
 */
unsigned char compile_module_to_object_file(const Module *module, const char *object_file_path, bool llvm_debug);

/**
 * compile_file_to_module will take an array of modules and file_paths, and will convert each file into a module
 * Outputted modules will still need to be passed through semantic analysis before it can provided to LLVM
 *
 * @param modules        - The array of output modules
 * @param file_paths     - The array of input file paths
 * @param num_file_paths - The number of file path inputs - should match the number of modules
 * @return               - 0 on success, 1 on error
 */
unsigned char compile_files_to_modules(Module *modules, char **file_path, size_t num_file_paths);

/**
 * analyse_modules expected already parsed modules and will perform semantic analysis on them
 *
 * @param modules     - The array of modules which should be analysed
 * @param num_modules - The amount of modules in the modules array
 * @return            - 0 on success, 1 on failure
 */
unsigned char analyse_modules(Module *modules, size_t num_modules);

/**
 * build_object_file_path takes an incoming file (expected to have mgs extension),
 * and returns the object file location that should be used for that file
 * Will always put the object file in the standard `/build` folder from the root directory
 *
 * @param input_path - The input MGS file path to convert to an object file path
 * @return           - The object file path - NULL if there was an error
                       Generated string is allocated on heap so must be freed by caller
 */
char *build_object_file_path(const char *input_path);

/**
 * build_exe_from_object_files will take a generated object file and link this into an native executable
 *
 * @param obj_file_paths - The file paths of all the object files we want to link into the executable
 * @param num_files      - The number of files in the obj_file_paths argument
 * @param output_folder  - The folder where the executable should be output in
 * @param exe_file_name  - The file name to give to the generated executable
 */
unsigned char build_exe_from_object_files(char **obj_file_paths, size_t num_files, const char *output_folder,
                                          const char *exe_file_name);

#endif // _COMPILER_H_
