#include "compiler.h"
#include "dynamic_array.h"
#include "lexer.h"
#include "parsing/module.h"
#include "sema/module.h"
#include "utils.h"
#include "llvm/llvm.h"
#include <stdio.h>
#include <string.h>

#define BUILD_FOLDER "build/"
#define OBJ_EXTENSION ".o"

unsigned char compile_file_to_object_file(const char *file_path, const char *object_file_path, bool llvm_debug) {
  unsigned char response_code = 0;
  char *file_name = NULL;
  Tokens tokens;
  tokens.elements = NULL;
  Module module;
  module_init(&module);

  char *file_data = read_file(file_path);
  if (file_data == NULL) {
    fprintf(stderr, "Failed to read file %s\n", file_path);
    response_code = 1;
    goto cleanup;
  }

  if (lexer_process_tokens(&tokens, file_data) != 0) {
    fprintf(stderr, "Failed to convert file input into tokens\n");
    response_code = 1;
    goto cleanup;
  }

  if (parse_module(&module, &tokens) != 0) {
    fprintf(stderr, "Failed to convert processed tokens into a module\n");
    response_code = 1;
    goto cleanup;
  }

  if (analyse_module(&module) != 0) {
    fprintf(stderr, "Failed to analyse module structure\n");
    response_code = 1;
    goto cleanup;
  }

  if (module_to_object_file(&module, object_file_path, llvm_debug) != 0) {
    fprintf(stderr, "Failed to build LLVM IR from module AST\n");
    response_code = 1;
    goto cleanup;
  }

cleanup:
  if (file_name != NULL)
    free(file_name);
  module_free(&module);
  dyn_array_free(&tokens);
  if (file_data != NULL)
    free(file_data);

  return response_code;
}

char *build_object_file_path(const char *input_path) {
  char *file_name = file_name_from_path(input_path);
  if (file_name == NULL) {
    fprintf(stderr, "Failed to extract file name from path\n");
    return NULL;
  }

  // TODO: Should the build folder location be relative to the output directory specified in the command line arguments?
  const size_t obj_file_len = strlen(BUILD_FOLDER) + strlen(file_name) + strlen(OBJ_EXTENSION) + 1;
  char *obj_file_path = malloc(obj_file_len * sizeof(char));
  assert(obj_file_path != NULL);

  if (snprintf(obj_file_path, obj_file_len, "%s%s%s", BUILD_FOLDER, file_name, OBJ_EXTENSION) < 0) {
    fprintf(stderr, "Failed to write object file path to string\n");
    free(file_name);
    free(obj_file_path);
    return NULL;
  }

  return obj_file_path;
}

unsigned char build_exe_from_object_files(const char *obj_file_path, const char *output_folder,
                                          const char *exe_file_name) {
  const size_t exe_file_len = strlen(output_folder) + strlen(exe_file_name) + 1;
  char *exe_file_path = malloc(exe_file_len * sizeof(char));
  assert(exe_file_path != NULL);

  if (snprintf(exe_file_path, exe_file_len, "%s%s", output_folder, exe_file_name) < 0) {
    fprintf(stderr, "Failed to write executable file path to string\n");
    free(exe_file_path);
    return 1;
  }

  if (obj_to_executable(obj_file_path, exe_file_path) != 0) {
    fprintf(stderr, "Failed to generate native executable from obj\n");
    free(exe_file_path);
    return 1;
  }

  free(exe_file_path);
  return 0;
}
