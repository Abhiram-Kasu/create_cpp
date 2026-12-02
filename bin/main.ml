
let fatal reason =
  prerr_endline reason;
  exit 1

type cppVersion = Cpp26 | Cpp23 | Cpp20 | Cpp17 | Cpp14 | Cpp11
module StringMap = Map.Make(String)

let cpp_version_map = StringMap.of_list [
  ("Cpp26", Cpp26);
  ("Cpp23", Cpp23);
  ("Cpp20", Cpp20);
  ("Cpp17", Cpp17);
  ("Cpp14", Cpp14);
  ("Cpp11", Cpp11)
]

let keys_to_string
    key_to_string
    map
    (seperator: string) =
  map
  |> StringMap.bindings
  |> List.map (fun (k, _) -> key_to_string k)
  |> String.concat seperator

let cpp_version_keys =
keys_to_string Fun.id cpp_version_map ", "

let defaultCppVersion = Cpp23
let parse_cpp_version str = StringMap.find_opt str cpp_version_map

type options = {
  name: string;
  version: cppVersion;
}

type fileSystemItem = File of string | Folder of string

let folder_exists folder_name =
  Sys.file_exists folder_name && Sys.is_directory folder_name

let create_folder folder_name =
  Sys.mkdir folder_name 0o777

let create = function
  | File name ->
    (open_out name) |> close_out
  | Folder name -> Sys.mkdir name 0o777


let get_str = function
  | File s | Folder s -> s

let ( /@ ) left right =
  Filename.concat left right

type command = { str: string; description: string; }
let run_command command =
match Sys.command command.str with
| 0 -> Ok ()
| x -> Error x

let fill_file file data =
  let stream = open_out file in
  Out_channel.output_string stream data;
  close_out stream

let build_cmake_file_content op =
  let standard =
    match op.version with
    | Cpp26 -> 26
    | Cpp23 -> 23
    | Cpp20 -> 20
    | Cpp17 -> 17
    | Cpp14 -> 14
    | Cpp11 -> 11
  in
  Printf.sprintf
    {|cmake_minimum_required(VERSION 3.30)
project(%s LANGUAGES CXX)

set(CMAKE_EXPORT_COMPILE_COMMANDS ON)
set(CMAKE_CXX_STANDARD %d)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_EXTENSIONS OFF)

add_executable(${PROJECT_NAME} src/main.cpp)
|}
    (Filename.basename op.name) standard
let main_cpp_file_content =
  {|
    #include <print>
    auto main() -> int {
      std::println("Hello World");
    }
    |}
let () =
  let args = Sys.argv in
  let _options =
    match args with
    | [| _; name; version |] -> (
        match parse_cpp_version version with
        | Some v -> { name; version = v }
        | None ->
            Printf.sprintf "Invalid Version\nValid versions are: %s" cpp_version_keys
            |> fatal)

    | [| _; name |] -> { name; version = defaultCppVersion }
    | _ -> fatal "Invalid Arguments; Usage: ./create_cpp <name> <cppversion>"
  in
  if folder_exists _options.name then fatal ("Folder " ^ _options.name ^ " already exists")
  else begin
  let base_folder = Folder _options.name in
  let src_folder = Folder (_options.name /@ "src") in
  let src_file = File (get_str src_folder /@ "main.cpp") in
  let cmake_file = File ( get_str base_folder /@ "CMakeLists.txt" ) in
  let build_folder = Folder ( get_str base_folder /@ "build" ) in
  let gitignore = File ( get_str base_folder /@ ".gitignore" ) in
  let all_files = [
base_folder
;src_folder
;src_file
;cmake_file
;build_folder
;gitignore] in
  List.iter create all_files;
  fill_file (get_str src_file) main_cpp_file_content;
  fill_file (get_str cmake_file) (build_cmake_file_content _options);
  Sys.chdir (get_str base_folder);
  let commands_to_run = [{ str = "cmake -S . -B build -G Ninja"; description = "CMake generation"}; { str = "cmake --build build"; description= "Build" }; { str = "ln -s build/compile_commands.json compile_commands.json"; description = "symlink for compile_commands.json"}] in
  match List.find_map (fun command ->
    match run_command command with
    | Ok _ -> None
    | Error e -> Some (command, e)
  ) commands_to_run with
  | Some (command, error) ->
      fatal ("Command: " ^ command.description ^
             " failed with non-zero exit code of: " ^ string_of_int error)
  | None -> ()







  end
