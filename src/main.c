#include "cmd_args.h"
#include "compiler.h"
#include "parsing/module.h"
#include "parsing/type.h"
#include "utils.h"

#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

void free_file_paths(char **file_paths, size_t num_files);
void free_modules(Module *modules, size_t num_modules);

int main(int argc, char **argv) {
  CmdArgs args;
  unsigned char result = cmd_args_process(&args, argc, argv);
  if (result == HELP_RESPONSE_CODE) {
    return 0;
  }

  if (result != 0) {
    fprintf(stderr, "Failed to read command line arguments\n");
    return 1;
  }

  char *object_file_paths[args.num_files];
  Module modules[args.num_files];
  for (size_t i = 0; i < args.num_files; i++) {
    object_file_paths[i] = NULL;
    module_init(&modules[i]);
  }

  if (compile_files_to_modules(modules, args.file_paths, args.num_files) != 0) {
    fprintf(stderr, "Failed to compile files into modules\n");
    cmd_args_free(&args);
    return 1;
  }

  if (analyse_modules(modules, args.num_files) != 0) {
    fprintf(stderr, "Failed to analyse modules\n");
    cmd_args_free(&args);
    return 1;
  }

  // TODO: Checking that exactly one module has a main function defined
  for (size_t i = 0; i < args.num_files; i++) {
    object_file_paths[i] = build_object_file_path(args.file_paths[i]);
    if (object_file_paths[i] == NULL) {
      return 1;
    }

    if (compile_module_to_object_file(&modules[i], object_file_paths[i], args.llvm_debug) != 0) {
      free_modules(modules, args.num_files);
      cmd_args_free(&args);
      free_file_paths(object_file_paths, args.num_files);
      return 1;
    }
  }

  char *file_name = file_name_from_path(args.file_paths[0]);
  assert(file_name != NULL);

  if (build_exe_from_object_files(object_file_paths, args.num_files, args.output_folder, file_name) != 0) {
    free_modules(modules, args.num_files);
    cmd_args_free(&args);
    free_file_paths(object_file_paths, args.num_files);
    return 1;
  }

  free_modules(modules, args.num_files);
  free_file_paths(object_file_paths, args.num_files);
  cmd_args_free(&args);
  return 0;
}

void free_file_paths(char **file_paths, size_t num_files) {
  for (size_t i = 0; i < num_files; i++) {
    if (file_paths[i] != NULL) {
      free(file_paths[i]);
    }
  }
}

void free_modules(Module *modules, size_t num_modules) {
  for (size_t i = 0; i < num_modules; i++) {
    module_free(&modules[i]);
  }
}
