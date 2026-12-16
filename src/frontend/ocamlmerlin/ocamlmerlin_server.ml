let merlin_timeout =
  try float_of_string (Sys.getenv "MERLIN_TIMEOUT") with _ -> 600.0

module Server = struct
  let process_request { Os_ipc.wd; environ; argv; context = _ } =
    match Array.to_list argv with
    | "stop-server" :: _ -> raise Exit
    | args -> New_merlin.run ~new_env:(Some environ) (Some wd) args

  let process_client client =
    let context = client.Os_ipc.context in
    Os_ipc.context_setup context;
    let close_with return_code =
      flush_all ();
      Os_ipc.context_close context ~return_code
    in
    match process_request client with
    | code -> close_with code
    | exception Exit ->
      close_with (-1);
      raise Exit
    | exception exn ->
      Logger.log ~section:"server" ~title:"process failed" "%a" Logger.exn exn;
      close_with (-1)

  let server_accept merlinid server =
    let rec loop total =
      let merlinid' = File_id.get Sys.executable_name in
      if total > merlin_timeout || not (File_id.check merlinid merlinid') then
        None
      else
        let timeout = max 10.0 (min 60.0 (merlin_timeout -. total)) in
        match Os_ipc.server_accept server ~timeout with
        | Some _ as result -> result
        | None -> loop (total +. timeout)
    in
    match Os_ipc.server_accept server ~timeout:1.0 with
    | Some _ as result -> result
    | None -> loop 1.0

  let rec loop merlinid server =
    match server_accept merlinid server with
    | None ->
      (* Timeout *)
      ()
    | Some client ->
      let continue =
        match process_client client with
        | exception Exit -> false
        | () -> true
      in
      if continue then loop merlinid server

  let start socket_path socket_fd =
    match Os_ipc.server_setup socket_path socket_fd with
    | None -> Logger.log ~section:"server" ~title:"cannot setup listener" ""
    | Some server ->
      (* If the client closes its connection, don't let it kill us with a SIGPIPE. *)
      if Sys.unix then Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
      loop (File_id.get Sys.executable_name) server;
      Os_ipc.server_close server
end

let run_batch path =
  try
    let path =
      match path with
      | [ path ] -> path
      | _ -> failwith (Printf.sprintf "Usage: %s batch <file>" Sys.argv.(0))
    in
    let ic = In_channel.open_text path in
    Fun.protect
      ~finally:(fun () -> In_channel.close ic)
      (fun () ->
        let rec loop exit_code =
          match In_channel.input_line ic with
          | None -> exit_code
          | Some "" -> loop exit_code
          | Some line ->
            let args, file =
              match Std.Shell.split_command line with
              | _merlin :: _mode :: rest -> (
                match List.rev rest with
                | file :: "<" :: rev_args -> (List.rev rev_args, file)
                | _ -> failwith ("expected a command but got: " ^ line))
              | _ -> failwith ("bad command: got " ^ line)
            in
            let file_ic = In_channel.open_text file in
            let code =
              Fun.protect
                ~finally:(fun () -> In_channel.close file_ic)
                (fun () ->
                  New_merlin.run ~fail_on_error:true ~ic:file_ic ~new_env:None
                    None args)
            in
            let exit_code = if code <> 0 then code else exit_code in
            loop exit_code
        in
        loop 0)
  with Failure msg | Sys_error msg ->
    Printf.eprintf "%s\n%!" msg;
    1

let main () =
  (* Setup env for extensions *)
  Unix.putenv "__MERLIN_MASTER_PID" (string_of_int (Unix.getpid ()));
  match List.tl (Array.to_list Sys.argv) with
  | "single" :: args -> exit (New_merlin.run ~new_env:None None args)
  | "batch" :: path -> exit (run_batch path)
  | "old-protocol" :: args -> Old_merlin.run args
  | [ "server"; socket_path; socket_fd ] -> Server.start socket_path socket_fd
  | ("-help" | "--help" | "-h" | "server") :: _ ->
    Printf.eprintf
      "Usage: %s <frontend> <arguments...>\n\
       Select the merlin frontend to execute. Valid values are:\n\n\
       - 'old-protocol' executes the merlin frontend from previous version.\n\
      \  It is a top level reading and writing commands in a JSON form.\n\n\
       - 'single' is a simpler frontend that reads input from stdin,\n\
      \  processes a single query and outputs result on stdout.\n\n\
       - 'server' works like 'single', but uses a background process to\n\
      \  speedup processing.\n\n\
       - 'batch' executes a list of commands from a file in a single process.\n\
       If no frontend is specified, it defaults to 'old-protocol' for\n\
       compatibility with existing editors.\n"
      Sys.argv.(0)
  | args -> Old_merlin.run args

let () =
  Lib_config.Json.set_pretty_to_string Yojson.Basic.pretty_to_string;
  let `Log_file_path log_file, `Log_sections sections = Log_info.get () in
  Logger.with_log_file log_file ~sections main
