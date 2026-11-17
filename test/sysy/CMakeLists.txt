set(sysy_make_args clean test)
if (NOTDEC_TEST_CLANG)
	list(APPEND sysy_make_args "CLANG=${NOTDEC_TEST_CLANG}")
endif()
add_test (NAME sysy-tests
  COMMAND make ${sysy_make_args}
  WORKING_DIRECTORY ${CMAKE_CURRENT_LIST_DIR}
)
