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
#define MAIN_MODULE_NAME "main"

unsigned char objs_to_executable(char **input_files, size_t num_files, const char *output_file);
unsigned char check_module_names(Module *modules, size_t num_modules);

unsigned char parse_modules(Module *modules, size_t num_modules) {
  for (size_t i = 0; i < num_modules; i++) {
    modules[i].tokens.elements = NULL;

    char *file_data = read_file(modules[i].file_path);
    if (file_data == NULL) {
      fprintf(stderr, "Failed to read file %s\n", modules[i].file_path);
      return 1;
    }

    if (lexer_process_tokens(&modules[i].tokens, file_data) != 0) {
      fprintf(stderr, "Failed to convert file input into tokens\n");
      free(file_data);
      return 1;
    }

    if (parse_module(&modules[i]) != 0) {
      fprintf(stderr, "Failed to convert processed tokens into a module\n");
      free(file_data);
      return 1;
    }

    free(file_data);
  }

  return 0;
}

unsigned char analyse_modules(Module *modules, size_t num_modules) {
  if (sort_modules(modules, num_modules) != 0) {
    fprintf(stderr, "Failed to sort modules\n");
    return 1;
  }

  if (check_module_names(modules, num_modules) != 0) {
    return 1;
  }

  for (size_t i = 0; i < num_modules; i++) {
    if (analyse_module(&modules[i]) != 0) {
      fprintf(stderr, "Failed to analyse module structure\n");
      return 1;
    }
  }

  return 0;
}

unsigned char module_to_object_file(const Module *module, const char *object_file_path, bool llvm_debug) {
  printf("Generating object file for module %s with file path %s\n", module->name, module->file_path);
  if (module_llvm_generation(module, object_file_path, llvm_debug) != 0) {
    fprintf(stderr, "Failed to build LLVM IR from module AST\n");
    return 1;
  }

  return 0;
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

unsigned char build_exe_from_object_files(char **obj_file_paths, size_t num_files, const char *output_folder,
                                          const char *exe_file_name) {
  const size_t exe_file_len = strlen(output_folder) + strlen(exe_file_name) + strlen("/") + 1;
  char *exe_file_path = malloc(exe_file_len * sizeof(char));
  assert(exe_file_path != NULL);

  if (snprintf(exe_file_path, exe_file_len, "%s/%s", output_folder, exe_file_name) < 0) {
    fprintf(stderr, "Failed to write executable file path to string\n");
    free(exe_file_path);
    return 1;
  }

  if (objs_to_executable(obj_file_paths, num_files, exe_file_path) != 0) {
    fprintf(stderr, "Failed to generate native executable from obj files\n");
    free(exe_file_path);
    return 1;
  }

  free(exe_file_path);
  return 0;
}

unsigned char objs_to_executable(char **input_files, size_t num_files, const char *output_file) {
  size_t cmd_len = strlen("clang ") + strlen(" -o ") + strlen(output_file);
  for (size_t i = 0; i < num_files; i++) {
    // +1 to account for spaces - trailing +1 will cover the null terminator as well
    cmd_len += strlen(input_files[i]) + 1;
  }

  char *command = malloc(cmd_len * sizeof(char));
  assert(command != NULL);

  assert(sprintf(command, "clang ") > 0);
  for (size_t i = 0; i < num_files; i++) {
    strcat(command, input_files[i]);
    strcat(command, " ");
  }

  strcat(command, "-o ");
  strcat(command, output_file);

  if (system(command) != 0) {
    fprintf(stderr, "Failed to generate executable from object file\n");
    free(command);
    return 1;
  }

  free(command);
  return 0;
}

unsigned char check_module_names(Module *modules, size_t num_modules) {
  bool found_main = false;

  for (size_t i = 0; i < num_modules; i++) {
    if (strcmp(modules[i].name, MAIN_MODULE_NAME) == 0) {
      found_main = true;
    }

    for (size_t j = 0; j < i; j++) {
      if (strcmp(modules[i].name, modules[j].name) == 0) {
        fprintf(stderr, "Module name %s used multiple times\n", modules[i].name);
        return 1;
      }
    }
  }

  if (!found_main) {
    fprintf(stderr, "All programs must provide a main module\n");
    return 1;
  }

  return 0;
}
