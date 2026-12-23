add_test(NAME structuring-smoke
  COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/run_structuring_smoke.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
)

add_test(NAME legacy-phoenix-removed
  COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/run_legacy_phoenix_removed.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
)

add_test(NAME structured-phoenix-available
  COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/run_structured_phoenix_available.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
)

add_test(NAME shared-structurer-registry
  COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/run_shared_structurer_registry.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
)

add_test(NAME sailr-bench2-migration
  COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/run_sailr_bench2_migration.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
)

add_test(NAME structuring-source-cases
  COMMAND ${Python3_EXECUTABLE}
          ${CMAKE_CURRENT_LIST_DIR}/source-cases/run_source_structuring_suite.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
)

add_executable(structuring-analysis-test
  structuring_analysis_test_main.cpp
  cases/goto.cpp
  cases/misc.cpp
  cases/overlay.cpp
  cases/phoenix.cpp
  cases/pipeline.cpp
  cases/regression.cpp
  cases/refine_cyclic.cpp
  cases/region.cpp
  cases/return.cpp
  cases/simplify.cpp
  cases/solidity.cpp
  cases/structured_cfg.cpp
  cases/switch.cpp
)
target_include_directories(structuring-analysis-test
  PRIVATE
  ${CMAKE_CURRENT_LIST_DIR}
)
target_link_libraries(structuring-analysis-test
  PRIVATE
  notdec-backend-c
  notdec-backend-structuring
  notdec-backend-solidity
)

add_test(NAME structuring-analysis
  COMMAND structuring-analysis-test
)

add_executable(skeleton-dsl-test
  skeleton_dsl_test.cpp
)
target_link_libraries(skeleton-dsl-test
  PRIVATE
  notdec-backend-structuring
)

add_test(NAME skeleton-dsl
  COMMAND skeleton-dsl-test
)

add_executable(cf-gkat-test
  cf_gkat_test.cpp
)
target_link_libraries(cf-gkat-test
  PRIVATE
  notdec-backend-structuring
)

add_test(NAME cf-gkat
  COMMAND cf-gkat-test
)

add_executable(interactive-structuring-test
  interactive_structuring_test.cpp
)
target_link_libraries(interactive-structuring-test
  PRIVATE
  notdec-backend-structuring
)

add_test(NAME interactive-structuring
  COMMAND interactive-structuring-test
)

add_test(NAME interactive-structuring-e2e
  COMMAND ${Python3_EXECUTABLE}
          ${CMAKE_CURRENT_LIST_DIR}/run_interactive_structuring_e2e.py
          --notdec-llvm2c $<TARGET_FILE:notdec-llvm2c-exe>
)
