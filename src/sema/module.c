#include "sema/module.h"

#include "dynamic_array.h"
#include "parsing/type.h"
#include "sema/data_type.h"
#include "sema/statement.h"
#include "sema/type_definition.h"
#include "sema/utils.h"
#include <stdio.h>
#include <string.h>

#define NUM_SCOPES_ESTIMATE 5

unsigned char analyse_func(SemaState *state, Function *func);
unsigned char analyse_parameters(SemaState *state, Fields *parameters);

bool depends_on_module(const char *module_name, const Includes *includes);

unsigned char analyse_module(Module *module) {
  Scopes scopes;
  dyn_array_init(&scopes, sizeof(void *), NUM_SCOPES_ESTIMATE);
  assert(scopes.elements != NULL);

  SemaState state = {
      .module = module,
      .scopes = scopes,
  };

  for (size_t i = 0; i < module->type_defs.count; i++) {
    if (analyse_type_definition(&state, &module->type_defs.elements[i]) != 0) {
      free_sema_state(&state);
      return 1;
    }
  }

  for (size_t i = 0; i < module->functions.count; i++) {
    dyn_array_insert(&state.scopes, &module->functions.elements[i]);
    if (analyse_func(&state, &module->functions.elements[i]) != 0) {
      free_sema_state(&state);
      return 1;
    }
    dyn_array_pop(&state.scopes);
  }

  module->requires_array_type = state.requires_array_type;

  free_sema_state(&state);
  return 0;
}

unsigned char sort_modules(Module *modules, size_t num_modules) {
  // No sorting required if either none or only a single module is provided
  if (num_modules == 0 || num_modules == 1) {
    return 0;
  }

  size_t sorted_idx = 0;
  while (sorted_idx < num_modules - 1) {
    if (modules[sorted_idx].includes.count == 0) {
      sorted_idx++;
      continue;
    }

    bool swapped = false;
    const Includes *includes = &modules[sorted_idx].includes;
    for (size_t i = 0; i < includes->count; i++) {
      bool found = false;
      for (size_t j = 0; j < num_modules; j++) {
        if (sorted_idx == j) {
          continue;
        }

        if (strcmp(modules[j].name, includes->elements[i].module_name) == 0) {
          if (depends_on_module(modules[sorted_idx].name, &modules[j].includes)) {
            fprintf(stderr, "Circular dependency detected between modules %s and %s\n", modules[sorted_idx].name,
                    modules[j].name);
            return 1;
          }

          found = true;
          if (j < sorted_idx) {
            // If the dependency is already before the dependant module, no swapping required
            break;
          }

          Module temp_module = modules[sorted_idx];
          modules[sorted_idx] = modules[j];
          modules[j] = temp_module;
          swapped = true;
          break;
        }
      }

      if (!found) {
        fprintf(stderr, "Unable to find module %s required in module %s\n", includes->elements[i].module_name,
                modules[sorted_idx].name);
        return 1;
      }

      if (!swapped) {
        break;
      }
    }

    if (!swapped) {
      sorted_idx++;
    }
  }

  // TOOD: This is ineffiecient as we have another nested loop, can this be improved
  // Needing todo this afer sorting the modules in order to ensure the references are correct
  for (size_t i = 0; i < num_modules; i++) {
    for (size_t j = 0; j < modules[i].includes.count; j++) {
      for (size_t k = 0; k < num_modules; k++) {
        if (strcmp(modules[i].includes.elements[j].module_name, modules[k].name) == 0) {
          modules[i].includes.elements[j].module_ref = &modules[k];
        }
      }
    }
  }

  return 0;
}

unsigned char analyse_block(SemaState *state, Block *block, const DataType *func_type) {
  unsigned char result = analyse_statements(state, block, func_type);
  if (result != 0) {
    return result;
  }

  return 0;
}

void free_sema_state(SemaState *state) { dyn_array_free(&state->scopes); }

// TODO: Handling function return type to ensure a pointer is not returned instead of a value
unsigned char analyse_func(SemaState *state, Function *func) {
  if (analyse_parameters(state, &func->parameters) != 0) {
    return 1;
  }

  if (!func->external && analyse_block(state, &func->block, &func->return_type) != 0) {
    return 1;
  }

  return analyse_data_type(state, &func->return_type, NULL);
}

unsigned char analyse_parameters(SemaState *state, Fields *parameters) {
  for (size_t i = 0; i < parameters->count; i++) {
    Field *param = &parameters->elements[i];
    Identifier *ident = &state->module->identifiers.elements[param->ident_idx];
    ident->scope = state->scopes.elements[state->scopes.count - 1];

    // Always set array parameters to have -1 length so runtime bounds checks will be added
    // TODO: These two checks should be part of analysing data type
    if (param->d_type.d_kind == D_ARRAY) {
      param->d_type.d_union.a_type.length = -1;
      ident->d_type.d_union.a_type.length = -1;
      if (!state->requires_array_type) {
        state->requires_array_type = true;
      }
    } else if (param->d_type.d_kind == D_STRING) {
      param->d_type.d_union.str_type.length = -1;
      ident->d_type.d_union.str_type.length = -1;
      if (!state->requires_array_type) {
        state->requires_array_type = true;
      }
    }
  }
  return 0;
}

bool depends_on_module(const char *module_name, const Includes *includes) {
  for (size_t i = 0; i < includes->count; i++) {
    if (strcmp(includes->elements[i].module_name, module_name) == 0) {
      return true;
    }
  }
  return false;
}
