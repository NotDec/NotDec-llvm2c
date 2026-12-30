add_library(notdec-backend-solidity STATIC
    BodyBuilder.cpp
    Printer.cpp
    Reader.cpp
    SolidityBackend.cpp
    TypePrinter.cpp
    Body/BodyExprUtil.cpp
    Body/BodyRender.cpp
    Body/BodyValueFormat.cpp
    Body/BodyStorage.cpp
    Body/BodyMemory.cpp
    Body/BodyTyping.cpp
    Body/BodyValueExpr.cpp
    Body/BodyReturn.cpp
    Body/BodyDemotedSlot.cpp
    Body/BodyReadBody.cpp
    Body/BodySignatureTables.cpp
    Body/BodySignatures.cpp
    Body/BodyRevert.cpp
    Body/BodyEvent.cpp
    Body/BodyStorageBytesFold.cpp
)

target_link_libraries(notdec-backend-solidity
    PUBLIC
    notdec-backend-core
    notdec-backend-structuring
)

target_include_directories(notdec-backend-solidity
    PUBLIC
    ../../include
    PRIVATE
    ${CMAKE_CURRENT_SOURCE_DIR}/Body
)

set_target_properties(notdec-backend-solidity
    PROPERTIES
        OUTPUT_NAME "notdec-backend-solidity"
)
