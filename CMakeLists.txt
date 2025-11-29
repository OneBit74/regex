cmake_minimum_required(VERSION 3.31)
project(alex)

set(CMAKE_CXX_STANDARD 26)
find_package(Tracy REQUIRED)
add_executable(main main.cpp consume.cpp)
target_link_libraries(main Tracy::TracyClient)
target_compile_options(main PRIVATE "/FAs")
