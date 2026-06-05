type status = Pending | Running | Completed | Failed
type job = { id : int; payload : string; status : status }

let status_to_string = function
  | Pending -> "pending"
  | Running -> "running"
  | Completed -> "completed"
  | Failed -> "failed"

let status_of_string = function
  | "pending" -> Some Pending
  | "running" -> Some Running
  | "completed" -> Some Completed
  | "failed" -> Some Failed
  | _ -> None

let print_job job =
  Printf.printf "%d: [%s] %s\n" job.id (status_to_string job.status) job.payload

let job_to_string job =
  Printf.sprintf "%d,%s,%s" job.id (status_to_string job.status) job.payload

let job_of_string line =
  match String.split_on_char ',' line with
  | [ id; status; payload ] ->
      begin match status_of_string status with
      | Some status -> Ok { id = int_of_string id; status; payload }
      | None -> Error "invalid status"
      end
  | _ -> Error "invalid format"
