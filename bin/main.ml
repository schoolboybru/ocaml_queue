open Cmdliner
open Ocaml_queue
open Job
open Queue
open Storage

let db_file = "jobs.txt"

let add_cmd =
  let payload =
    Arg.(required (pos 0 (some string) None (info [] ~docv:"PAYLOAD")))
  in
  let run payload =
    let jobs = load_jobs db_file in
    let jobs = add_job payload jobs in
    save_job db_file jobs;
    List.iter print_job jobs
  in
  Cmd.make (Cmd.info "add" ~doc:"Add a job") Term.(const run $ payload)

let list_cmd =
  let run () =
    let jobs = load_jobs db_file in
    List.iter print_job jobs
  in
  Cmd.make (Cmd.info "list" ~doc:"List joibs") Term.(const run $ const ())

let complete_cmd =
  let id = Arg.(required (pos 0 (some int) None (info [] ~docv:"ID"))) in
  let run id =
    let jobs = load_jobs db_file in
    match update_status id Completed jobs with
    | Ok jobs ->
        save_job db_file jobs;
        List.iter print_job jobs
    | Error (Job_not_found id) -> Printf.printf "Job %d not found\n" id
  in
  Cmd.make
    (Cmd.info "complete" ~doc:"Mark a job as completed")
    Term.(const run $ id)

let delete_cmd =
  let id = Arg.(required (pos 0 (some int) None (info [] ~docv:"ID"))) in
  let run id =
    let jobs = load_jobs db_file in
    match delete_job id jobs with
    | Ok jobs ->
        save_job db_file jobs;
        List.iter print_job jobs
    | Error (Job_not_found id) -> Printf.printf "Job %d not found\n id" id
  in
  Cmd.make (Cmd.info "delete" ~doc:"Delete a job") Term.(const run $ id)

let cmd =
  Cmd.group
    (Cmd.info "ocaml_queue" ~doc:"A tiny job queue CLI")
    [ add_cmd; list_cmd; complete_cmd; delete_cmd ]

let () = exit (Cmd.eval cmd)
