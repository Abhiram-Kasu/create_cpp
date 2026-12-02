let check condition message =
  if not condition then failwith message

let run args =
  let command = String.concat " " (List.map Filename.quote args) in
  check (Sys.command command = 0) ("Command failed: " ^ command)

let rec remove_tree path =
  match (Unix.lstat path).Unix.st_kind with
  | Unix.S_DIR ->
      Array.iter (fun name -> remove_tree (Filename.concat path name))
        (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path

let () =
  let generator =
    if Filename.is_relative Sys.argv.(1) then
      Filename.concat (Sys.getcwd ()) Sys.argv.(1)
    else Sys.argv.(1)
  in
  let original_dir = Sys.getcwd () in
  let temp_dir = Filename.temp_file "create_cpp_test_" "" in
  Sys.remove temp_dir;
  Unix.mkdir temp_dir 0o700;
  Fun.protect
    ~finally:(fun () -> Sys.chdir original_dir; remove_tree temp_dir)
    (fun () ->
      Sys.chdir temp_dir;
      Unix.mkdir "tmp" 0o700;
      run [generator; "tmp/test_project"];
      List.iter
        (fun path -> check (Sys.file_exists path) ("Missing file: " ^ path))
        [ "tmp/test_project/CMakeLists.txt";
          "tmp/test_project/src/main.cpp";
          "tmp/test_project/.gitignore" ];
      check
        (Unix.readlink "tmp/test_project/compile_commands.json"
         = "build/compile_commands.json")
        "Incorrect compile_commands.json symlink";
      check (Sys.file_exists "tmp/test_project/compile_commands.json")
        "compile_commands.json symlink target is missing";
      let output = "output.txt" in
      let command =
        Filename.quote "tmp/test_project/build/test_project"
        ^ " > " ^ Filename.quote output
      in
      check (Sys.command command = 0) "Generated executable failed";
      let actual = In_channel.with_open_bin output In_channel.input_all in
      check (actual = "Hello World\n")
        (Printf.sprintf "Unexpected output: %S" actual))
