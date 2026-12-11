type t = {
  (* Raw output *)
  errcode: int;
  stdout: string;
  stderr: string;
  (* Time used *)
  rtime: float;
  utime: float;
  stime: float;
  (* Peak memory in kB, if it was measured *)
  maxrss: int option;
}

let pp out (r : t) : unit =
  Format.fprintf out
    "(@[:errcode %d@ rtime %.2f@ :utime %.2f@ :stime %.2f@ :maxrss %a@ \
     :stdout %S@ :stderr %S@])"
    r.errcode r.rtime r.utime r.stime
    (Format.pp_print_option
       ~none:(fun out () -> Format.pp_print_string out "none")
       Format.pp_print_int)
    r.maxrss r.stdout r.stderr
