open Job

let save_job filename jobs =
  let oc = open_out filename in

  List.iter
    (fun job ->
      output_string oc (job_to_string job);
      output_char oc '\n')
    jobs;

  close_out oc

let load_jobs filename =
  if Sys.file_exists filename then
    let ic = open_in filename in

    let rec loop acc =
      try
        let line = input_line ic in
        match job_of_string line with
        | Ok job -> loop (job :: acc)
        | Error _ -> loop acc
      with End_of_file ->
        close_in ic;
        List.rev acc
    in
    loop []
  else []
