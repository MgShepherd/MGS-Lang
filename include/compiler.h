#ifndef _COMPILER_H_
#define _COMPILER_H_

#include <llvm-c/Core.h>

typedef struct {
  bool llvm_debug;
  const char *file_path;
  const char *object_file_path;
} CompilerInput;

/**
 * compile_file_to_object_file will take an input MGS file path and perform all compilation steps to generate a object
 * file
 * Will perform lexical and semantic analysis as well as using LLVM to generate the object file
 *
 * @param file_path        - The path to the input MGS file
 * @param object_file_path - The location to write the generated object file to
 * @param llvm_debug       - Whether to output the generated LLVM module to stdout for debugging purposese
 */
unsigned char compile_file_to_object_file(const char *file_path, const char *object_file_path, bool llvm_debug);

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
