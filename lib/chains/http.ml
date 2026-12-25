(* HTTP and JSON-RPC transport with timeouts; every call yields a [result]. *)

open Lwt.Infix
open Json

let default_timeout_s = 20.0
let user_agent = "wallet-watcher/0.3"

let headers =
  Cohttp.Header.of_list
    [ ("content-type", "application/json"); ("user-agent", user_agent) ]

let with_basic_auth ~user ~password =
  Cohttp.Header.add_authorization headers (`Basic (user, password))

let with_timeout ?(timeout_s = default_timeout_s) label thread =
  Lwt.pick
    [ thread; (Lwt_unix.sleep timeout_s >|= fun () -> Error (label ^ ": timed out")) ]

let error_message label code body =
  (* Some gateways answer errors with a full HTML page. *)
  let snippet = String.sub body 0 (min 120 (String.length body)) in
  Printf.sprintf "%s: HTTP %d %s" label code (single_line snippet)

type fetched = {
  code : int;
  headers : Cohttp.Header.t;
  body : string;
}

let exchange (resp, body) =
  Cohttp_lwt.Body.to_string body >|= fun body ->
  { code = Cohttp.Code.code_of_status (Cohttp.Response.status resp);
    headers = Cohttp.Response.headers resp;
    body }

(* Zerion's demo key allows one call per second and reports the wait in
   [ratelimit-org-second-reset] or [ratelimit-reset]. A daily reset is tens of
   thousands of seconds; that is not a retry delay. *)
let retry_after_s headers =
  let number name =
    match Cohttp.Header.get headers name with
    | None -> None
    | Some s -> float_of_string_opt (String.trim s)
  in
  let within name =
    match number name with Some v when v >= 0. && v <= 30. -> Some v | _ -> None
  in
  let chosen =
    match
      List.find_map within
        [ "ratelimit-org-second-reset"; "ratelimit-reset"; "retry-after" ]
    with
    | Some v -> v
    | None -> 1.
  in
  min 5. (max 1. chosen)

let read_response label pair =
  exchange pair >|= fun fetched ->
  if fetched.code >= 200 && fetched.code < 300 then Ok fetched.body
  else Error (error_message label fetched.code fetched.body)

let guard label request =
  Lwt.catch
    request
    (fun exn -> Lwt.return (Error (Printf.sprintf "%s: %s" label (Printexc.to_string exn))))

let get_response ?(headers = headers) ?timeout_s ?(label = "GET") url =
  with_timeout ?timeout_s label
  @@ guard label (fun () ->
       Cohttp_lwt_unix.Client.get ~headers (Uri.of_string url)
       >>= fun pair ->
       exchange pair >|= fun fetched -> Ok fetched)

let get ?headers ?timeout_s ?(label = "GET") url =
  get_response ?headers ?timeout_s ~label url >|= function
  | Error e -> Error e
  | Ok { code; body; _ } when code >= 200 && code < 300 -> Ok body
  | Ok { code; body; _ } -> Error (error_message label code body)

let post_json ?(headers = headers) ?timeout_s ?(label = "POST") url payload =
  let body = Cohttp_lwt.Body.of_string (Yojson.Basic.to_string payload) in
  with_timeout ?timeout_s label
  @@ guard label (fun () ->
       Cohttp_lwt_unix.Client.post ~headers ~body (Uri.of_string url)
       >>= read_response label)

let fetch_json ~label thread extract =
  thread >|= fun response ->
  let* body = response in
  let* json = parse_json body in
  extract json |> Result.map_error (fun e -> Printf.sprintf "%s: %s" label e)

let rpc_result json =
  match member "error" json with
  | Some err when err <> `Null ->
    let msg =
      match path [ "error"; "message" ] json with
      | Some (`String m) -> m
      | _ -> Yojson.Basic.to_string err
    in
    Error ("rpc error: " ^ msg)
  | _ -> ( match member "result" json with
    | Some r -> Ok r
    | None -> missing [ "result" ])

let rpc_payload ~meth ~params =
  `Assoc
    [ ("jsonrpc", `String "2.0"); ("id", `Int 1); ("method", `String meth);
      ("params", `List params) ]

let rpc_call ~label ~url ~meth ~params = post_json ~label url (rpc_payload ~meth ~params)

let fetch_single ~asset ~label fetch parse =
  fetch_json ~label fetch parse
  >|= Result.map (fun amount -> [ Snapshot.holding asset amount ])
