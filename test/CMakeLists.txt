
find_package(Python3 REQUIRED COMPONENTS Interpreter)

add_executable(phi-demote-test
  phi_demote_test.cpp
)
target_link_libraries(phi-demote-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME phi-demote
  COMMAND phi-demote-test
)

add_test(NAME phi-demote-htypes
  COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/phi_demote_htypes_smoke.py
          --notdec $<TARGET_FILE:notdec>
)

add_executable(phi-demote-bottom-htype-test
  phi_demote_bottom_htype_test.cpp
)
target_link_libraries(phi-demote-bottom-htype-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME phi-demote-bottom-htype
  COMMAND phi-demote-bottom-htype-test
)

add_executable(type-manager-set-lowering-test
  type_manager_set_lowering_test.cpp
)
target_link_libraries(type-manager-set-lowering-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME type-manager-set-lowering
  COMMAND type-manager-set-lowering-test
)

add_executable(diagnostics-noise-test
  diagnostics_noise_test.cpp
)
target_link_libraries(diagnostics-noise-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME diagnostics-noise
  COMMAND diagnostics-noise-test
)

add_executable(decl-printer-zero-param-test
  decl_printer_zero_param_test.cpp
)
target_link_libraries(decl-printer-zero-param-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME decl-printer-zero-param
  COMMAND decl-printer-zero-param-test
)

add_executable(external-decl-prototype-test
  external_decl_prototype_test.cpp
)
target_link_libraries(external-decl-prototype-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME external-decl-prototype
  COMMAND external-decl-prototype-test
)

add_executable(binary-pointer-arith-test
  binary_pointer_arith_test.cpp
)
target_link_libraries(binary-pointer-arith-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME binary-pointer-arith
  COMMAND binary-pointer-arith-test
)

add_executable(cast-array-type-test
  cast_array_type_test.cpp
)
target_link_libraries(cast-array-type-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME cast-array-type
  COMMAND cast-array-type-test
)

add_executable(va-arg-test
  va_arg_test.cpp
)
target_link_libraries(va-arg-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME va_arg
  COMMAND va-arg-test
)

add_executable(anon-struct-param-ref-test
  anon_struct_param_ref_test.cpp
)
target_link_libraries(anon-struct-param-ref-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME anon-struct-param-ref
  COMMAND anon-struct-param-ref-test
)

add_executable(overflow-intrinsic-aggregate-test
  overflow_intrinsic_aggregate_test.cpp
)
target_link_libraries(overflow-intrinsic-aggregate-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME overflow-intrinsic-aggregate
  COMMAND overflow-intrinsic-aggregate-test
)

add_executable(aggregate-return-struct-test
  aggregate_return_struct_test.cpp
)
target_link_libraries(aggregate-return-struct-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME aggregate-return-struct
  COMMAND aggregate-return-struct-test
)

add_executable(stmt-cleanup-test
  stmt_cleanup_test.cpp
)
target_link_libraries(stmt-cleanup-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME stmt-cleanup
  COMMAND stmt-cleanup-test
)

add_executable(local-var-coalescing-test
  local_var_coalescing_test.cpp
)
target_link_libraries(local-var-coalescing-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME local-var-coalescing
  COMMAND local-var-coalescing-test
)

add_executable(ptr-float-cast-test
  ptr_float_cast_test.cpp
)
target_link_libraries(ptr-float-cast-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME ptr-float-cast
  COMMAND ptr-float-cast-test
)

add_executable(memory-decl-globals-test
  memory_decl_globals_test.cpp
)
target_link_libraries(memory-decl-globals-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME memory-decl-globals
  COMMAND memory-decl-globals-test
)

add_executable(cgen-wp18-regression-test
  cgen_wp18_regression_test.cpp
)
target_link_libraries(cgen-wp18-regression-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME cgen-wp18-regression
  COMMAND cgen-wp18-regression-test
)

add_executable(pointer-diff-codegen-test
  pointer_diff_codegen_test.cpp
)
target_link_libraries(pointer-diff-codegen-test
  PRIVATE
  notdec-backend-c
)
add_test(NAME pointer-diff-codegen
  COMMAND pointer-diff-codegen-test
)

set(NOTDEC_TEST_LOCAL_CLANG "")
if (NOTDEC_TEST_CLANG)
  set(NOTDEC_TEST_LOCAL_CLANG "${NOTDEC_TEST_CLANG}")
elseif (EXISTS "${NOTDEC_LLVM_INSTALL_DIR}/bin/clang")
  set(NOTDEC_TEST_LOCAL_CLANG "${NOTDEC_LLVM_INSTALL_DIR}/bin/clang")
endif()
if (NOT NOTDEC_TEST_LOCAL_CLANG OR
    NOT EXISTS "${NOTDEC_TEST_LOCAL_CLANG}")
  message(FATAL_ERROR
    "tests require the local LLVM 22 clang; set "
    "-DNOTDEC_TEST_CLANG=/path/to/llvm-22.1.0.obj/bin/clang or "
    "-DNOTDEC_LLVM_INSTALL_DIR=/path/to/llvm-22.1.0.obj")
endif()

add_executable(cast-cmp-intmin-test
  cast_cmp_intmin_test.cpp
)
target_link_libraries(cast-cmp-intmin-test
  PRIVATE
  notdec-backend-c
)
target_compile_definitions(cast-cmp-intmin-test PRIVATE
  NOTDEC_TEST_CLANG_PATH="${NOTDEC_TEST_LOCAL_CLANG}"
)
add_test(NAME cast-cmp-intmin
  COMMAND cast-cmp-intmin-test
)

add_test(NAME cgen-syntax-regressions
  COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/cgen_syntax_regressions.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
)

add_test(NAME cgen-zero-param-void
  COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/cgen_zero_param_void_test.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
          --clang "${NOTDEC_TEST_LOCAL_CLANG}"
)

add_test(NAME s18-c1-6b-trap-and-paren
  COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/s18_c1_6b_trap_and_paren_test.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
          --notdec $<TARGET_FILE:notdec>
          --clang "${NOTDEC_TEST_LOCAL_CLANG}"
)

add_test(NAME s19-c1-2-bswap-and-readability
  COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/s19_c1_2_bswap_and_readability_test.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
          --notdec $<TARGET_FILE:notdec>
          --clang "${NOTDEC_TEST_LOCAL_CLANG}"
)

add_executable(s19-c1-2-readability-test
  s19_c1_2_readability_test.cpp
)
target_link_libraries(s19-c1-2-readability-test
  PRIVATE
  notdec-backend-c
)
target_compile_definitions(s19-c1-2-readability-test PRIVATE
  NOTDEC_TEST_CLANG_PATH="${NOTDEC_TEST_LOCAL_CLANG}"
)
add_test(NAME s19-c1-2-readability
  COMMAND s19-c1-2-readability-test
)

add_executable(s20-c1-1-intrinsics-and-member-paren-test
  s20_c1_1_intrinsics_and_member_paren_test.cpp
)
target_link_libraries(s20-c1-1-intrinsics-and-member-paren-test
  PRIVATE
  notdec-backend-c
)
target_compile_definitions(s20-c1-1-intrinsics-and-member-paren-test PRIVATE
  NOTDEC_TEST_CLANG_PATH="${NOTDEC_TEST_LOCAL_CLANG}"
)
add_test(NAME s20-c1-1-intrinsics-and-member-paren
  COMMAND s20-c1-1-intrinsics-and-member-paren-test
)

add_test(NAME s20-c1-1-e2e
  COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/s20_c1_1_intrinsics_and_member_paren_test.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
          --notdec $<TARGET_FILE:notdec>
          --clang "${NOTDEC_TEST_LOCAL_CLANG}"
)

add_test(NAME s16-lowering-regressions
  COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/s16_lowering_regressions.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
)

add_subdirectory(sysy)
add_subdirectory(structuring)

add_executable(solidity-event-table-test
  solidity_event_table_test.cpp
)
target_include_directories(solidity-event-table-test
  PRIVATE
  ${CMAKE_CURRENT_LIST_DIR}/../lib/Solidity/Body
)
target_link_libraries(solidity-event-table-test
  PRIVATE
  notdec-backend-c
  notdec-backend-solidity
)
add_test(NAME solidity-event-table-test
  COMMAND solidity-event-table-test
)
