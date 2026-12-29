set(CMAKE_CXX_STANDARD 23)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
include(GoogleTest)
set(CMAKE_MODULE_PATH ${CMAKE_MODULE_PATH} "${CMAKE_SOURCE_DIR}/cmake")

set(gtest_force_shared_crt OFF CACHE BOOL "" FORCE)
set(gtest_disable_pthreads ON CACHE BOOL "" FORCE)


mark_as_advanced(
        BUILD_GMOCK BUILD_GTEST BUILD_SHARED_LIBS
        gtest_build_tests
        gtest_force_shared_crt gtest_disable_pthreads
)

set_target_properties(gtest PROPERTIES FOLDER extern)
set_target_properties(gtest_main PROPERTIES FOLDER extern)
set_target_properties(gmock PROPERTIES FOLDER extern)
set_target_properties(gmock_main PROPERTIES FOLDER extern)

set(TEST_SRC "")
file(GLOB_RECURSE TEST_SRC ${SRC})
message(STATUS "Test sources: ${TEST_SRC}")
message(STATUS "parser sources: ${parser_SOURCE_DIR}")
macro(package_add_test TESTNAME)
    #INCLUDE_DIRECTORIES()

    include_directories(../src ${parser_INCLUDE_DIRS} ${LLVM_INCLUDE_DIRS} ${PROJECT_BINARY_DIR})
    # create an exectuable in which the tests will be stored
    add_executable(${TESTNAME} ${TEST_SRC} ${ARGN})
    # link the Google test infrastructure, mocking library, and a default main fuction to
    # the test executable.  Remove g_test_main if writing your own main function.
    target_link_libraries(${TESTNAME} gtest gmock gtest_main)
    target_link_libraries(${TESTNAME} ${llvm_libs} parser)
    set(TEST_WORKING_DIRECTORY "${PROJECT_BINARY_DIR}/tests")

    if (WIN32)
        # Avoid starting the test executable separately for every GoogleTest case on Windows.
        add_test(NAME ${TESTNAME} COMMAND $<TARGET_FILE:${TESTNAME}>)
        set_tests_properties(${TESTNAME} PROPERTIES
                WORKING_DIRECTORY "$<TARGET_FILE_DIR:${TESTNAME}>"
                VS_DEBUGGER_WORKING_DIRECTORY "$<TARGET_FILE_DIR:${TESTNAME}>"
        )
    else ()
        gtest_discover_tests(${TESTNAME}
                WORKING_DIRECTORY $<TARGET_FILE_DIR:${TESTNAME}>
                PROPERTIES VS_DEBUGGER_WORKING_DIRECTORY "$<TARGET_FILE_DIR:${TESTNAME}>"
        )
    endif ()
    set_target_properties(${TESTNAME} PROPERTIES FOLDER tests)
endmacro()

macro(package_add_test_with_libraries TESTNAME FILES LIBRARIES TEST_WORKING_DIRECTORY)

    add_executable(} ${FILES})
    llvm_map_components_to_libnames(llvm_libs support core irreader)
    target_link_libraries(${TESTNAME} ${llvm_libs})

    target_link_libraries(${TESTNAME} gtest gmock gtest_main ${LIBRARIES})
    if (WIN32)
        add_test(NAME ${TESTNAME} COMMAND $<TARGET_FILE:${TESTNAME}>)
        set_tests_properties(${TESTNAME} PROPERTIES
                WORKING_DIRECTORY "${TEST_WORKING_DIRECTORY}"
                VS_DEBUGGER_WORKING_DIRECTORY "${TEST_WORKING_DIRECTORY}"
        )
    else ()
        gtest_discover_tests(${TESTNAME}
                WORKING_DIRECTORY ${TEST_WORKING_DIRECTORY}
                PROPERTIES VS_DEBUGGER_WORKING_DIRECTORY "${TEST_WORKING_DIRECTORY}"
        )
    endif ()
    set_target_properties(${TESTNAME} PROPERTIES FOLDER tests)
endmacro()


package_add_test(zeus_test compiler_test.cpp plattform_tests.cpp lexer_test.cpp ast_test.cpp markdown_test.cpp)
if (MSVC)
    set_source_files_properties(
            "${CMAKE_CURRENT_SOURCE_DIR}/../src/compiler/backends/llvm_backend.cpp"
            PROPERTIES COMPILE_OPTIONS "/std:c++20"
    )
endif ()
message(STATUS $<TARGET_FILE_DIR:zeus_test>)
message(STATUS ${CMAKE_SOURCE_DIR})
add_custom_command(TARGET zeus_test POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E copy_directory
        ${CMAKE_SOURCE_DIR}/compiler/tests/testfiles/ $<TARGET_FILE_DIR:zeus_test>/testfiles/)

add_custom_command(TARGET zeus_test POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E copy_directory
        ${CMAKE_SOURCE_DIR}/compiler/tests/projecteuler/ $<TARGET_FILE_DIR:zeus_test>/projecteuler/)

add_custom_command(TARGET zeus_test POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E copy_directory
        ${CMAKE_SOURCE_DIR}/compiler/tests/errortests/ $<TARGET_FILE_DIR:zeus_test>/errortests/)
add_custom_command(TARGET zeus_test POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E copy_directory
        ${CMAKE_SOURCE_DIR}/compiler/tests/warntests/ $<TARGET_FILE_DIR:zeus_test>/warntests/)
add_custom_command(TARGET zeus_test POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E copy_directory
        ${CMAKE_SOURCE_DIR}/compiler/tests/stdlib/ $<TARGET_FILE_DIR:zeus_test>/stdlib/)
add_custom_command(TARGET zeus_test POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E copy_directory
        ${CMAKE_SOURCE_DIR}/stdlib/ $<TARGET_FILE_DIR:zeus_test>/stdlib/)
