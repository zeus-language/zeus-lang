cmake_minimum_required(VERSION 3.16)
project(zeusls)
set(CMAKE_CXX_STANDARD 20)

include(../cmake/CPM.cmake)
CPMAddPackage(
        NAME lsp
        GIT_REPOSITORY "https://github.com/leon-bckl/lsp-framework"
        GIT_SUBMODULES ""
        GIT_TAG "db64fac3eea5b36888b801cc0c8b081a377f1914"
        #     OPTIONS "LSP_INSTALL Off"
)
file(GLOB SRC
        src/lsp/CompilerOptions.cpp
        src/lsp/LanguageServer.cpp
)

find_package(lsp 2.0.0 EXACT REQUIRED)
set(LSP_BUILD_DIR "${lsp_BINARY_DIR}/generated")
message("gen dir: ${LSP_GENERATED_FILES_DIR}")
message("gen dir: ${LSP_BUILD_DIR}")


# MSVC requires RequestResult to have an explicitly noexcept-movable closure capture.
# Keep this compatibility patch in the build until the pinned lsp-framework release includes it.
# GH Issue: https://github.com/leon-bckl/lsp-framework/issues/43
if (CMAKE_CXX_COMPILER_ID STREQUAL "MSVC")
    set(LSP_REQUEST_RESULT_HEADER "${lsp_SOURCE_DIR}/lsp/request_result.h")
    if (EXISTS "${LSP_REQUEST_RESULT_HEADER}")
        file(READ "${LSP_REQUEST_RESULT_HEADER}" LSP_REQUEST_RESULT_HEADER_CONTENT)
        if (NOT LSP_REQUEST_RESULT_HEADER_CONTENT MATCHES "RequestResult\\(RequestResult&&\\)")
            string(REPLACE
                    "\n\t[[nodiscard]] auto requestId() const"
                    "\n\tRequestResult(RequestResult&&) noexcept = default;\n\n\t[[nodiscard]] auto requestId() const"
                    LSP_REQUEST_RESULT_HEADER_CONTENT
                    "${LSP_REQUEST_RESULT_HEADER_CONTENT}")
            file(WRITE "${LSP_REQUEST_RESULT_HEADER}" "${LSP_REQUEST_RESULT_HEADER_CONTENT}")
        endif ()
    endif ()
endif ()
add_executable(${PROJECT_NAME} main.cpp ${SRC})
# Make the headers in src available for includes
target_include_directories(${PROJECT_NAME} PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}/src ${LSP_BUILD_DIR})

target_link_libraries(zeusls PRIVATE lsp parser)