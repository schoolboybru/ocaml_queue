open Job

type queue_error = Job_not_found of int

let next_id jobs = List.length jobs + 1

let add_job payload jobs =
  { id = next_id jobs; payload; status = Pending } :: jobs

let rec find_job id jobs = List.find_opt (fun job -> job.id = id) jobs

let delete_job id jobs =
  match find_job id jobs with
  | None -> Error (Job_not_found id)
  | Some _ -> Ok (List.filter (fun job -> job.id != id) jobs)

let rec exists id = function
  | [] -> false
  | job :: rest -> job.id = id || exists id rest

let update_status id status jobs =
  match find_job id jobs with
  | None -> Error (Job_not_found id)
  | Some _ ->
      Ok
        (List.map
           (fun job -> if job.id = id then { job with status } else job)
           jobs)

let list_jobs jobs = jobs
