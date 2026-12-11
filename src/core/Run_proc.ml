module Log = (val Logs.src_log (Logs.Src.create "run-proc"))

let int_of_process_status = function
  | Unix.WEXITED i | Unix.WSIGNALED i | Unix.WSTOPPED i -> i

(* There is no version of [create_process] that opens a shell, so we roll our
   own version of [open_process] . *)
let sh cmd =
  if Sys.unix || Sys.cygwin then
    Unix.create_process "/bin/sh" [| "/bin/sh"; "-c"; cmd |]
  else if Sys.win32 then (
    let shell =
      try Sys.getenv "COMSPEC"
      with Not_found -> raise Unix.(Unix_error (ENOEXEC, "sh", cmd))
    in
    Unix.create_process shell [| shell; "/c"; cmd |]
  ) else
    Format.kasprintf failwith "Unsupported OS type: %s" Sys.os_type

(* Available as [Filename.null] on OCaml >= 4.10 *)
let null () =
  if Sys.unix || Sys.cygwin then
    "/dev/null"
  else if Sys.win32 then
    "NUL"
  else
    (* Nobody is running benchpress with js_of_ocaml… right? *)
    Format.kasprintf failwith "Unsupported OS type: %s" Sys.os_type

(* Path to GNU time, used to measure the CPU time and peak memory of each run,
   or [None] if it is missing or not GNU (BSD and BusyBox [time] reject [-f]
   and [-o]). *)
let gnu_time =
  lazy
    (let bin = "/usr/bin/time" in
     let nul = null () in
     let probe = Printf.sprintf "%s -f %%M -o %s true >%s 2>&1" bin nul nul in
     if Sys.command probe = 0 then
       Some bin
     else
       None)

(* Like [sh], but under GNU time, which writes "<user s> <sys s> <maxrss kB>"
   as the last line of [usage_file]. Earlier lines may report how the command
   ended, e.g. "Command terminated by signal 9". *)
let sh_timed ~time ~usage_file cmd =
  Unix.create_process time
    [|
      time;
      "-f";
      "%U %S %M";
      "-o";
      usage_file;
      "--";
      "/bin/sh";
      "-c";
      cmd;
    |]

(* [(utime, stime, maxrss)] from the last line of [usage_file]. *)
let read_usage usage_file =
  let lines = CCIO.with_in usage_file CCIO.read_lines_l in
  match List.rev (List.filter (fun l -> String.trim l <> "") lines) with
  | last :: _ ->
    (try Some (Scanf.sscanf last " %f %f %d" (fun u s m -> u, s, m))
     with Scanf.Scan_failure _ | Failure _ | End_of_file -> None)
  | [] -> None

let run cmd : Run_proc_result.t =
  (* create temporary files for stdout, stderr and resource usage *)
  try
    Misc.with_ram_file "stdout" "" @@ fun stdout_f ->
    Misc.with_ram_file "stderr" "" @@ fun stderr_f ->
    Misc.with_ram_file "usage" "" @@ fun usage_f ->
    let stdout_fd = Unix.openfile stdout_f [ O_WRONLY; O_KEEPEXEC ] 0o640 in
    let stderr_fd = Unix.openfile stderr_f [ O_WRONLY; O_KEEPEXEC ] 0o640 in
    let stdin_fd = Unix.openfile (null ()) [ O_RDONLY; O_KEEPEXEC ] 0o000 in
    (* call process and block *)
    let errcode, rtime =
      let start = Ptime_clock.now () in
      let pid =
        match Lazy.force gnu_time with
        | Some time ->
          sh_timed ~time ~usage_file:usage_f cmd stdin_fd stdout_fd stderr_fd
        | None -> sh cmd stdin_fd stdout_fd stderr_fd
      in
      let _, status = Unix.waitpid [] pid in
      (* Compute time used by the command *)
      let rtime =
        Ptime.diff (Ptime_clock.now ()) start |> Ptime.Span.to_float_s
      in
      int_of_process_status status, rtime
    in
    let stdout = CCIO.with_in stdout_f @@ CCIO.read_all in
    let stderr = CCIO.with_in stderr_f @@ CCIO.read_all in
    Unix.close stdout_fd;
    Unix.close stderr_fd;
    Unix.close stdin_fd;
    Log.debug (fun k ->
        k "(@[run.done@ :errcode %d@ :cmd %a@ :stdout %s@ :stdout_f %s@]"
          errcode Misc.Pp.pp_str cmd stdout stdout_f);
    (* without GNU time the usage file stays empty, so this gives [None] *)
    let utime, stime, maxrss =
      match read_usage usage_f with
      | Some (utime, stime, maxrss) -> utime, stime, Some maxrss
      | None -> 0., 0., None
    in
    Log.debug (fun k -> k "stdout:\n%s\nstderr:\n%s" stdout stderr);
    { Run_proc_result.stdout; stderr; errcode; rtime; utime; stime; maxrss }
  with e ->
    {
      stdout = "";
      stderr = "benchpress error: " ^ Printexc.to_string e;
      errcode = 1;
      rtime = 0.;
      utime = 0.;
      stime = 0.;
      maxrss = None;
    }
