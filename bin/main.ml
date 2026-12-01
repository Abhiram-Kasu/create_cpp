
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
  List.iter create all_files

  end
