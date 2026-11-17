set(sysy_make_args clean test)
if (NOTDEC_TEST_CLANG)
	list(APPEND sysy_make_args "CLANG=${NOTDEC_TEST_CLANG}")
endif()
# The Makefile's default path is the standalone-submodule layout; when built as
# part of the main tree the tool lands under this build directory instead.
list(APPEND sysy_make_args "LLVM2C=$<TARGET_FILE:notdec-llvm2c-exe>")
add_test (NAME sysy-tests
  COMMAND make ${sysy_make_args}
  WORKING_DIRECTORY ${CMAKE_CURRENT_LIST_DIR}
)
