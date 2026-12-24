#ifndef _SEMA_TERMINAL_H_
#define _SEMA_TERMINAL_H_

#include "parsing/type.h"
#include "sema/module.h"

unsigned char analyse_func_call(SemaState *state, const FunctionCall *func_call, const DataType *expr_type);

unsigned char analyse_ident_key(SemaState *state, IdentifierKey *ident_key, const DataType *expr_type);

unsigned char analyse_primitive_literal(PrimitiveLiteral *primitive_lit, const Token *sign, const DataType *expr_type);

unsigned char analyse_struct_literal(SemaState *state, StructLiteral *struct_lit, const DataType *expr_type);

unsigned char analyse_struct_access(SemaState *state, StructAccess *struct_access, const DataType *expr_type);

unsigned char analyse_array_literal(SemaState *state, ArrayLiteral *array_lit, const DataType *expr_type);

unsigned char analyse_string_literal(SemaState *state, StringLiteral *string_lit, const DataType *expr_type);

unsigned char analyse_array_access(SemaState *state, ArrayAccess *array_access, const DataType *expr_type);

unsigned char analyse_module_access(SemaState *state, ModuleAccess *module_access, const DataType *expr_type);

unsigned char analyse_numeric_literal(PrimitiveLiteral *numeric_lit, bool is_negative, const DataType *expr_type);

#endif // _SEMA_TERMINAL_H_
