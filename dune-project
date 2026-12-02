(lang dune 3.22)

(name create_cpp)

(generate_opam_files true)

(source
 (github Abhiram-Kasu/create_cpp))

(authors "Abhiram Kasu <abhiram.kasu@gmail.com>")

(maintainers "Abhiram Kasu <abhiram.kasu@gmail.com>")

(package
 (name create_cpp)
 (synopsis "Create a C++ project with CMake")
 (description "Generate a C++ starter project, configure it with CMake, and build it with Ninja.")
 (depends ocaml)
 (tags
  ("cpp" "cmake" "ninja")))
