cmake_minimum_required(VERSION 3.31)
project(alex)

set(HWY_ENABLE_TESTS FALSE)
add_subdirectory(highway)

set(CMAKE_CXX_STANDARD 26)
find_package(Tracy REQUIRED)
add_executable(main alex.hpp alex_simd.hpp main.cpp consume.cpp)
target_link_libraries(main Tracy::TracyClient hwy)
target_compile_options(main PRIVATE "/FAs")
