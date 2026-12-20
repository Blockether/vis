cmake_minimum_required(VERSION 3.16)
project(vis-zonos C CXX)
set(CMAKE_C_STANDARD 11)
set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_POSITION_INDEPENDENT_CODE ON)

# ggml: static, CPU only, portable.
set(BUILD_SHARED_LIBS OFF CACHE BOOL "" FORCE)
set(GGML_BACKEND_DL OFF CACHE BOOL "" FORCE)
set(GGML_NATIVE OFF CACHE BOOL "" FORCE)
set(GGML_METAL OFF CACHE BOOL "" FORCE)
set(GGML_BLAS OFF CACHE BOOL "" FORCE)
set(GGML_CUDA OFF CACHE BOOL "" FORCE)
set(GGML_OPENMP OFF CACHE BOOL "" FORCE)
set(GGML_BUILD_TESTS OFF CACHE BOOL "" FORCE)
set(GGML_BUILD_EXAMPLES OFF CACHE BOOL "" FORCE)
add_subdirectory(ggml)

# Embeds a registry JSON file as generated/<header>: unsigned char <symbol>[] and size_t <symbol>_len.
function(zonos3_embed_json source symbol header)
    file(READ ${source} hex HEX)
    string(LENGTH "${hex}" hex_len)
    math(EXPR ZONOS3_EMBED_LEN "${hex_len} / 2")
    string(REGEX REPLACE "([0-9a-f][0-9a-f])" "0x\\1," ZONOS3_EMBED_BYTES "${hex}")
    set(ZONOS3_EMBED_SOURCE ${source})
    set(ZONOS3_EMBED_SYMBOL ${symbol})
    configure_file(src/embed-json.h.in ${CMAKE_CURRENT_BINARY_DIR}/generated/${header} @ONLY)
endfunction()
zonos3_embed_json(${CMAKE_CURRENT_SOURCE_DIR}/registries/languages.json zonos3_languages_json zonos3-languages-json.h)
zonos3_embed_json(${CMAKE_CURRENT_SOURCE_DIR}/registries/generation.json zonos3_generation_json zonos3-generation-json.h)
zonos3_embed_json(${CMAKE_CURRENT_SOURCE_DIR}/registries/short_text.json zonos3_short_text_json zonos3-short-text-json.h)

find_package(Threads REQUIRED)
add_library(zonos3-lmdb STATIC vendor/lmdb/mdb.c vendor/lmdb/midl.c)
target_include_directories(zonos3-lmdb PUBLIC vendor/lmdb)
target_link_libraries(zonos3-lmdb PUBLIC Threads::Threads)
if (MSVC)
    target_compile_options(zonos3-lmdb PRIVATE /w)
else()
    target_compile_options(zonos3-lmdb PRIVATE -w)
endif()

add_library(vis-zonos STATIC
    src/zonos3-text.cpp
    src/zonos3.cpp src/zonos3-graph.cpp src/zonos3-sampler.cpp src/zonos3-prompt.cpp src/zonos3-tokenizer.cpp
    src/zonos3-steer.cpp src/zonos3-languages.cpp src/zonos3-generation.cpp src/zonos3-phonemes.cpp
    src/zonos3-laci.cpp src/zonos3-span-follow.cpp src/zonos3-short-text.cpp src/zonos3-accent.cpp src/zonos3-edit.cpp
    src/zac.cpp src/zac-encoder.cpp src/ssl-encoder.cpp src/spk-encoder.cpp src/audio-decode.cpp src/wav.cpp
    src/vis-zonos.cpp)
# Keep the tensor kernels in ggml at full speed.
if (NOT MSVC AND CMAKE_CXX_COMPILER_ID MATCHES "Clang|GNU")
    target_compile_options(vis-zonos PRIVATE $<$<CONFIG:Release>:-Os>)
endif()
target_include_directories(vis-zonos PUBLIC src ggml/include PRIVATE vendor ${CMAKE_CURRENT_BINARY_DIR}/generated)
target_link_libraries(vis-zonos PUBLIC ggml zonos3-lmdb ${CMAKE_DL_LIBS})
if (APPLE)
    find_library(ACCELERATE_FRAMEWORK Accelerate REQUIRED)
    target_link_libraries(vis-zonos PRIVATE ${ACCELERATE_FRAMEWORK})
endif()
install(TARGETS vis-zonos zonos3-lmdb ggml ggml-base ggml-cpu ARCHIVE DESTINATION lib)
