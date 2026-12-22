#include "cmd_args.h"
#include "compiler.h"
#include "utils.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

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

  char *object_file_path = build_object_file_path(args.filepath);
  if (object_file_path == NULL) {
    return 1;
  }

  char *file_name = file_name_from_path(object_file_path);
  if (file_name == NULL) {
    fprintf(stderr, "Failed to extract file name from path\n");
    free(object_file_path);
    return 1;
  }

  if (compile_file_to_object_file(args.filepath, object_file_path, args.llvm_debug) != 0) {
    free(object_file_path);
    free(file_name);
    return 1;
  }

  if (build_exe_from_object_files(object_file_path, args.output_folder, file_name) != 0) {
    free(object_file_path);
    free(file_name);
    return 1;
  }

  free(file_name);
  free(object_file_path);
  return 0;
}
