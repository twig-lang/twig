cmake_minimum_required(VERSION 4.3.4)

project(
  "tl"
  LANGUAGES CXX
  VERSION 0.0.1
  HOMEPAGE_URL "https://github.com/twig-lang/tl"
  DESCRIPTION "The language of all time"
)

# TODO: remove
set(CMAKE_CXX_STANDARD 23 REQUIRED)
set(CMAKE_CXX_EXTENSIONS NO)

add_executable("twc"
  "src/main.cpp"
)

target_include_directories("twc" PUBLIC "src")
