cmake_minimum_required(VERSION 3.20)
project(glsl_to_json CXX)

set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
if(NOT CMAKE_BUILD_TYPE)
  set(CMAKE_BUILD_TYPE Release)
endif()

# Only glslang's front end is needed: no SPIR-V output, HLSL, optimizer,
# tools, or tests.
set(GLSLANG_SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/../third_party/glslang"
    CACHE PATH "glslang source tree (the pinned submodule)")
set(BUILD_SHARED_LIBS OFF CACHE BOOL "" FORCE)
set(BUILD_EXTERNAL OFF CACHE BOOL "" FORCE)
set(ENABLE_SPIRV OFF CACHE BOOL "" FORCE)
set(ENABLE_HLSL OFF CACHE BOOL "" FORCE)
set(ENABLE_OPT OFF CACHE BOOL "" FORCE)
set(ENABLE_GLSLANG_BINARIES OFF CACHE BOOL "" FORCE)
set(GLSLANG_TESTS OFF CACHE BOOL "" FORCE)
set(GLSLANG_ENABLE_INSTALL OFF CACHE BOOL "" FORCE)
add_subdirectory("${GLSLANG_SOURCE_DIR}" glslang EXCLUDE_FROM_ALL)

find_package(Python3 REQUIRED COMPONENTS Interpreter)
set(INTERMEDIATE_H "${GLSLANG_SOURCE_DIR}/glslang/Include/intermediate.h")
add_custom_command(
  OUTPUT "${CMAKE_CURRENT_BINARY_DIR}/op_names.inc"
  COMMAND Python3::Interpreter "${CMAKE_CURRENT_SOURCE_DIR}/gen_op_names.py"
          "${INTERMEDIATE_H}" "${CMAKE_CURRENT_BINARY_DIR}/op_names.inc"
  DEPENDS "${CMAKE_CURRENT_SOURCE_DIR}/gen_op_names.py" "${INTERMEDIATE_H}")

add_executable(glsl-to-json src/main.cpp "${CMAKE_CURRENT_BINARY_DIR}/op_names.inc")
target_include_directories(glsl-to-json PRIVATE "${GLSLANG_SOURCE_DIR}" "${CMAKE_CURRENT_BINARY_DIR}")
# glslang is built without RTTI; the includer subclasses one of its classes.
target_compile_options(glsl-to-json PRIVATE -fno-rtti)
target_link_libraries(glsl-to-json PRIVATE glslang glslang-default-resource-limits)
install(TARGETS glsl-to-json RUNTIME DESTINATION bin)
