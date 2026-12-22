#include "cmd_args.h"
#include "compiler.h"
#include "utils.h"

#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

void free_file_paths(char **file_paths, size_t num_files);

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
  for (size_t i = 0; i < args.num_files; i++) {
    object_file_paths[i] = NULL;
  }

  // TODO: Checking that exactly one module has a main function defined
  for (size_t i = 0; i < args.num_files; i++) {
    object_file_paths[i] = build_object_file_path(args.file_paths[i]);
    if (object_file_paths[i] == NULL) {
      return 1;
    }

    if (compile_file_to_object_file(args.file_paths[i], object_file_paths[i], args.llvm_debug) != 0) {
      cmd_args_free(&args);
      free_file_paths(object_file_paths, args.num_files);
      return 1;
    }
  }

  char *file_name = file_name_from_path(args.file_paths[0]);
  assert(file_name != NULL);

  if (build_exe_from_object_files(object_file_paths, args.num_files, args.output_folder, file_name) != 0) {
    cmd_args_free(&args);
    free_file_paths(object_file_paths, args.num_files);
    return 1;
  }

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
