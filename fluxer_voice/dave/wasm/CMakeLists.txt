# SPDX-License-Identifier: AGPL-3.0-or-later
cmake_minimum_required(VERSION 3.20)

project(fluxer_libdave_wasm LANGUAGES CXX C)

set(LIBDAVE_SOURCE_DIR "" CACHE PATH "The vendored libdave cpp tree")
if (NOT EXISTS "${LIBDAVE_SOURCE_DIR}/CMakeLists.txt")
  message(FATAL_ERROR "LIBDAVE_SOURCE_DIR must name the vendored libdave cpp tree")
endif()

set(FLUXER_DAVE_CPP_DIR "${CMAKE_CURRENT_SOURCE_DIR}/../cpp")

add_subdirectory("${LIBDAVE_SOURCE_DIR}" libdave)

target_sources(
  libdave
  PRIVATE
    "${FLUXER_DAVE_CPP_DIR}/dave_outbound_encryptor.cpp"
    "${FLUXER_DAVE_CPP_DIR}/dave_cipher_suites.cpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/outbound_encryptor_bindings.cpp"
)
target_include_directories(libdave PRIVATE "${FLUXER_DAVE_CPP_DIR}")
target_link_options(libdave PRIVATE "-sEMBIND_AOT" "-sDYNAMIC_EXECUTION=0")
