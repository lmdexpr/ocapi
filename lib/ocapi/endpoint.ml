type meth = [ `GET | `POST | `PUT | `PATCH | `DELETE ]

let meth_to_string = function
  | `GET -> "GET"
  | `POST -> "POST"
  | `PUT -> "PUT"
  | `PATCH -> "PATCH"
  | `DELETE -> "DELETE"

type schemaless
type complete

module Codec = struct
  type ('a, 'd) t = {
    name : string option;
    schema : Yojson.Safe.t;
    to_json : 'a -> Yojson.Safe.t;
    of_json : Yojson.Safe.t -> 'a;
  }

  let make ?name ~schema to_json of_json = { name; schema; to_json; of_json }

  (* The empty schema accepts anything; the type keeps it out of the document anyway. *)
  let custom to_json of_json = { name = None; schema = `Assoc []; to_json; of_json }
  let name t = t.name
  let schema t = t.schema
  let to_json t = t.to_json
  let of_json t = t.of_json
end

module Prism = struct
  type ('r, 'a) t = { inject : 'a -> 'r; project : 'r -> 'a option; constructor : string option }

  let make ~inject ~project = { inject; project; constructor = None }
  let named constructor t = { t with constructor = Some constructor }
  let id = { inject = Fun.id; project = Option.some; constructor = None }
  let ok = { inject = Result.ok; project = Result.to_option; constructor = Some "Ok" }

  let error =
    {
      inject = Result.error;
      project = (function Error e -> Some e | Ok _ -> None);
      constructor = Some "Error";
    }

  let some = { inject = Option.some; project = Fun.id; constructor = Some "Some" }

  let none =
    {
      inject = (fun () -> None);
      project = (function None -> Some () | Some _ -> None);
      constructor = Some "None";
    }
end

module Request = struct
  type t = {
    meth : meth;
    segments : string list;
    query : (string * string list) list;
    header : string -> string option;
    body : unit -> string;
    params : (string * string) list;
  }
end

module Reply = struct
  type body = Empty | Json of Yojson.Safe.t | Raw of string
  type t = { status : int; headers : (string * string) list; body : body }

  let json ?(headers = []) status json = { status; headers; body = Json json }
  let empty status = { status; headers = []; body = Empty }
end

module Encoded = struct
  type t = {
    params : (string * string) list;
    query : (string * string list) list;
    headers : (string * string) list;
    cookies : (string * string) list;
    body : string option;
  }

  let empty = { params = []; query = []; headers = []; cookies = []; body = None }

  let append a b =
    {
      params = a.params @ b.params;
      query = a.query @ b.query;
      headers = a.headers @ b.headers;
      cookies = a.cookies @ b.cookies;
      body = (match a.body with Some _ as body -> body | None -> b.body);
    }
end

module Provide = struct
  type parameter = {
    name : string;
    in_ : [ `Path | `Query | `Header | `Cookie ];
    required : bool;
    description : string option;
    schema : Yojson.Safe.t;
    example : Yojson.Safe.t option;
  }

  let parameter ~in_ ~required ?example ?description ~schema name =
    { name; in_; required; description; schema; example }

  type body_unread
  type body_read

  (* ['i] and ['o] are the body's state before and after the provider; only the interface uses
     them. *)
  type body = { name : string option; schema : Yojson.Safe.t; content_type : string }

  type ('q, 'a, 'i, 'o, 'd) t = {
    security : string list list;
    parameters : parameter list;
    request_body : body option;
    responses : (int * string option) list;
    rejections : (int * (string option * Yojson.Safe.t)) list;
    (* Path parameters given their own [valid], by name; the others take [Path.valid]. *)
    path_checks : (string * (string -> bool)) list;
    encode : 'q -> (Encoded.t, string) result;
    resolve : Request.t -> ('a, Reply.t) result;
  }

  let described responses = List.map (fun (status, d) -> status, Some d) responses

  let checked ?security ?(parameters = []) ?(responses = []) ~encode resolve =
    {
      security = Option.to_list security;
      parameters;
      request_body = None;
      responses = described responses;
      rejections = [];
      path_checks = [];
      encode;
      resolve;
    }

  let make ?security ?parameters ?responses ?(encode = Fun.const Encoded.empty) resolve =
    checked ?security ?parameters ?responses ~encode:(fun q -> Ok (encode q)) resolve

  let return a = make (fun _ -> Ok a)
  let map f t = { t with resolve = (fun request -> t.resolve request |> Result.map f) }
  let contramap f t = { t with encode = (fun q -> t.encode (f q)) }

  let both a b =
    {
      security = a.security @ b.security;
      parameters = a.parameters @ b.parameters;
      (* The interface lets at most one of them have a body. *)
      request_body = (match a.request_body with Some _ as r -> r | None -> b.request_body);
      responses = a.responses @ b.responses;
      rejections = a.rejections @ b.rejections;
      path_checks = a.path_checks @ b.path_checks;
      encode =
        (fun q -> Result.bind (a.encode q) @@ fun x -> b.encode q |> Result.map @@ Encoded.append x);
      resolve =
        (fun request ->
          match a.resolve request with
          | Error _ as e -> e
          | Ok x -> b.resolve request |> Result.map @@ fun y -> x, y);
    }

  let require ?(responses = []) on_error t =
    {
      t with
      responses = t.responses @ described responses;
      resolve =
        (fun request -> t.resolve request |> Fun.flip Result.bind @@ Result.map_error on_error);
    }

  let require_json ~status ?description (codec : (_, _) Codec.t) reject t =
    let t = require (fun e -> Reply.json status (codec.to_json (reject e))) t in
    {
      t with
      responses = t.responses @ [ status, description ];
      rejections = t.rejections @ [ status, (codec.name, codec.schema) ];
    }

  let resolve t request = t.resolve request
  let encode t q = t.encode q
end

module Syntax = struct
  let ( let+ ) t f = Provide.map f t
  let ( and+ ) = Provide.both
end

module Value = struct
  type ('a, 'd) t = { schema : Yojson.Safe.t; parse : string -> 'a option; print : 'a -> string }

  let make ~schema parse print = { schema; parse; print }
  let custom parse print = { schema = `Assoc []; parse; print }

  (* What the server would reject is not sent: it would come back as an error the contract does
     not declare. *)
  let printed value name v =
    let s = value.print v in
    match value.parse s with
    | Some _ -> Ok s
    | None -> Error (Printf.sprintf "%s: the server does not accept %S" name s)

  let string = make ~schema:(`Assoc [ "type", `String "string" ]) Option.some Fun.id

  let int_schema ?minimum ?maximum () =
    let bound key = Option.fold ~none:[] ~some:(fun n -> [ key, `Int n ]) in
    `Assoc ((("type", `String "integer") :: bound "minimum" minimum) @ bound "maximum" maximum)

  (* Decimal only: [int_of_string] also takes [0x10], [0b11], [1_000] and [+5], which a JSON
     Schema [integer] does not describe. *)
  let decimal s =
    let digits =
      match s with "" -> "" | s when s.[0] = '-' -> String.sub s 1 (String.length s - 1) | s -> s
    in
    if digits <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) digits then
      int_of_string_opt s
    else
      None

  let int ?minimum ?maximum () =
    let above n = Option.fold minimum ~none:true ~some:(fun m -> n >= m) in
    let below n = Option.fold maximum ~none:true ~some:(fun m -> n <= m) in
    make ~schema:(int_schema ?minimum ?maximum ())
      (fun s ->
        match decimal s with Some n when above n && below n -> Some n | Some _ | None -> None)
      string_of_int

  let bool =
    make
      ~schema:(`Assoc [ "type", `String "boolean" ])
      (function "true" -> Some true | "false" -> Some false | _ -> None)
      string_of_bool
end

module Path = struct
  (* An allow-list: a deny-list leaves room for the interpretation to shift with the order of
     decoding and dot-segment normalisation. *)
  let valid value =
    value <> ""
    && String.for_all
         (function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true | _ -> false)
         value

  let hex = function
    | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' as c -> Some (Char.code c - Char.code 'a' + 10)
    | 'A' .. 'F' as c -> Some (Char.code c - Char.code 'A' + 10)
    | _ -> None

  (* [None] for a ['%'] without two hex digits after it. *)
  let percent_decoded s =
    let n = String.length s in
    let decoded = Buffer.create n in
    let rec go i =
      if i >= n then
        Some (Buffer.contents decoded)
      else if s.[i] <> '%' then (
        Buffer.add_char decoded s.[i];
        go (i + 1))
      else if i + 2 < n then
        match
          hex s.[i + 1], hex s.[i + 2]
        with
        | Some h, Some l ->
          Buffer.add_char decoded (Char.chr ((h * 16) + l));
          go (i + 3)
        | _ -> None
      else
        None
    in
    go 0

  (* Unreserved characters, and [':'] and ['@'], which a segment may hold as they are. *)
  let percent_encoded value =
    String.to_seq value
    |> Seq.map (function
      | ('A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' | ':' | '@') as c ->
        String.make 1 c
      | c -> Printf.sprintf "%%%02X" (Char.code c))
    |> List.of_seq |> String.concat ""

  (* Whatever [valid] allows, a value stays within its segment (no ['/'], no dot segment) and on
     one line (no control character). *)
  let confined v =
    v <> "" && v <> "." && v <> ".."
    && not (String.exists (function '/' | '\000' .. '\031' | '\127' -> true | _ -> false) v)

  let decoded ~valid segment =
    match percent_decoded segment with
    | Some v when confined v && valid v -> Some v
    | Some _ | None -> None

  let value ?description ?valid (value : (_, _) Value.t) name get =
    let parameter =
      Provide.parameter ~in_:`Path ~required:true ?description ~schema:value.schema name
    in
    let provider =
      Provide.checked ~parameters:[ parameter ] ~encode:(fun q ->
        Value.printed value name (get q)
        |> Result.map @@ fun s -> { Encoded.empty with params = [ name, s ] })
      @@ fun (request : Request.t) ->
      List.assoc_opt name request.params
      |> Fun.flip Option.bind value.parse
      |> Option.to_result ~none:(Reply.empty 404)
    in
    { provider with Provide.path_checks = Option.fold valid ~none:[] ~some:(fun v -> [ name, v ]) }

  let string ?description ?valid name get = value ?description ?valid Value.string name get
end

module Query = struct
  type error = [ `Missing | `Invalid ]

  (* As [Uri.get_query_param]: the values of the first occurrence of the key, joined with ','. *)
  let raw ~unique name query =
    match List.filter (fun (key, _) -> String.equal key name) query with
    | [] -> Ok None
    | [ (_, values) ] -> Ok (Some (String.concat "," values))
    | (_, values) :: _ :: _ ->
      if unique then Error `Invalid else Ok (Some (String.concat "," values))

  let param ~required ?example ?description (value : (_, _) Value.t) name ~encode decode =
    let parameter =
      Provide.parameter ~in_:`Query ~required ?example ?description ~schema:value.schema name
    in
    Provide.checked ~parameters:[ parameter ] ~encode:(fun q ->
      encode q |> Result.map @@ fun query -> { Encoded.empty with query })
    @@ fun (request : Request.t) -> Ok (decode request.query)

  let parse (value : (_, _) Value.t) s = value.parse s |> Option.to_result ~none:`Invalid

  let required ?(unique = false) ?example ?description value name get =
    param ~required:true ?example ?description value name ~encode:(fun q ->
      Value.printed value name (get q) |> Result.map @@ fun s -> [ name, [ s ] ])
    @@ fun query ->
    match raw ~unique name query with
    | Error _ as e -> e
    | Ok None -> Error `Missing
    | Ok (Some s) -> parse value s

  let optional ?(unique = false) ?example ?description value name get =
    param ~required:false ?example ?description value name ~encode:(fun q ->
      match get q with
      | None -> Ok []
      | Some v -> Value.printed value name v |> Result.map @@ fun s -> [ name, [ s ] ])
    @@ fun query ->
    match raw ~unique name query with
    | Error _ as e -> e
    | Ok None -> Ok None
    | Ok (Some s) -> parse value s |> Result.map Option.some
end

module Header = struct
  type error = Query.error

  (* OpenAPI ignores header parameters of these names: Authorization belongs to the security
     schemes, the others to the media types. *)
  let reserved = [ "authorization"; "content-type"; "accept" ]

  let param ~required ?example ?description (value : (_, _) Value.t) name ~encode decode =
    if List.mem (String.lowercase_ascii name) reserved then
      invalid_arg ("the header " ^ name ^ " is not a parameter; declare it as security or media");
    let parameter =
      Provide.parameter ~in_:`Header ~required ?example ?description ~schema:value.schema name
    in
    Provide.checked ~parameters:[ parameter ] ~encode:(fun q ->
      encode q |> Result.map @@ fun headers -> { Encoded.empty with headers })
    @@ fun (request : Request.t) -> Ok (decode (request.header name))

  let parse (value : (_, _) Value.t) s = value.parse s |> Option.to_result ~none:`Invalid

  let required ?example ?description value name get =
    param ~required:true ?example ?description value name ~encode:(fun q ->
      Value.printed value name (get q) |> Result.map @@ fun s -> [ name, s ])
    @@ function
    | None -> Error `Missing
    | Some s -> parse value s

  let optional ?example ?description value name get =
    param ~required:false ?example ?description value name ~encode:(fun q ->
      match get q with
      | None -> Ok []
      | Some v -> Value.printed value name v |> Result.map @@ fun s -> [ name, s ])
    @@ function
    | None -> Ok None
    | Some s -> parse value s |> Result.map Option.some
end

module Cookie = struct
  type error = Query.error

  (* RFC 6265 §4.1.1: a value with anything else would end the cookie or the header. *)
  let octet = function
    | '\x21' | '\x23' .. '\x2B' | '\x2D' .. '\x3A' | '\x3C' .. '\x5B' | '\x5D' .. '\x7E' -> true
    | _ -> false

  let printed value name v =
    Value.printed value name v
    |> Fun.flip Result.bind @@ fun s ->
       if String.for_all octet s then
         Ok s
       else
         Error (Printf.sprintf "%s: %S is not a cookie value" name s)

  let find name header =
    header
    |> Option.map (String.split_on_char ';')
    |> Option.value ~default:[]
    |> List.find_map @@ fun pair ->
       match String.index_opt pair '=' with
       | Some i when String.trim (String.sub pair 0 i) = name ->
         Some (String.trim (String.sub pair (i + 1) (String.length pair - i - 1)))
       | Some _ | None -> None

  let param ~required ?example ?description (value : (_, _) Value.t) name ~encode decode =
    let parameter =
      Provide.parameter ~in_:`Cookie ~required ?example ?description ~schema:value.schema name
    in
    Provide.checked ~parameters:[ parameter ] ~encode:(fun q ->
      encode q |> Result.map @@ fun cookies -> { Encoded.empty with cookies })
    @@ fun (request : Request.t) -> Ok (decode (find name (request.header "cookie")))

  let parse (value : (_, _) Value.t) s = value.parse s |> Option.to_result ~none:`Invalid

  let required ?example ?description value name get =
    param ~required:true ?example ?description value name ~encode:(fun q ->
      printed value name (get q) |> Result.map @@ fun s -> [ name, s ])
    @@ function
    | None -> Error `Missing
    | Some s -> parse value s

  let optional ?example ?description value name get =
    param ~required:false ?example ?description value name ~encode:(fun q ->
      match get q with
      | None -> Ok []
      | Some v -> printed value name v |> Result.map @@ fun s -> [ name, s ])
    @@ function
    | None -> Ok None
    | Some s -> parse value s |> Result.map Option.some
end

module Body = struct
  let provider ~name ~schema ~content_type ~encode resolve =
    {
      (Provide.make
         ~encode:(fun q ->
           { Encoded.empty with headers = [ "content-type", content_type ]; body = Some (encode q) })
         resolve)
      with
      request_body = Some { name; schema; content_type };
    }

  let json (codec : (_, _) Codec.t) get =
    provider ~name:codec.name ~schema:codec.schema ~content_type:"application/json"
      ~encode:(fun q -> Yojson.Safe.to_string (codec.to_json (get q)))
    @@ fun (request : Request.t) ->
    (* Reading the body is the adapter's; its failures (limits, cancellation) must propagate.
       [of_json] is the caller's codec; which exceptions it raises cannot be known here. *)
    let body = request.body () in
    match codec.of_json (Yojson.Safe.from_string body) with
    | value -> Ok (Ok value)
    | exception exn -> Ok (Error (`Malformed (Printexc.to_string exn)))

  let raw ?name ~schema ~content_type get =
    provider ~name ~schema ~content_type ~encode:get @@ fun (request : Request.t) ->
    Ok (request.body ())
end

module Response = struct
  type content = No_content | Schema of string option * Yojson.Safe.t

  type 'r produced = {
    content : content;
    select : 'r -> ((string * string) list * Reply.body) option;
    decode : (string * string) list -> string -> ('r, string) result option;
    documented_headers : (string * string) list;
    constructor : string option;
    discriminator : (string * string) option;
  }

  type 'r origin = Produced of 'r produced | Outside
  type ('r, 'd) case = { status : int; description : string option; origin : 'r origin }

  (* The caller's decoder; which exceptions it raises cannot be known here. *)
  let decoded of_json body =
    match of_json (Yojson.Safe.from_string body) with
    | value -> Ok value
    | exception exn -> Error (Printexc.to_string exn)

  let empty ~status ?description (prism : (_, unit) Prism.t) =
    {
      status;
      description;
      origin =
        Produced
          {
            content = No_content;
            select = (fun r -> prism.project r |> Option.map @@ fun () -> [], Reply.Empty);
            (* Only an empty body: a case of the same status with a body must get the chance
               to decode it. *)
            documented_headers = [];
            constructor = prism.constructor;
            discriminator = None;
            decode = (fun _ body -> if body = "" then Some (Ok (prism.inject ())) else None);
          };
    }

  let json ~status ?description ?discriminator (codec : (_, _) Codec.t) (prism : _ Prism.t) =
    {
      status;
      description;
      origin =
        Produced
          {
            content = Schema (codec.name, codec.schema);
            select =
              (fun r -> prism.project r |> Option.map @@ fun a -> [], Reply.Json (codec.to_json a));
            documented_headers = [];
            constructor = prism.constructor;
            discriminator;
            decode = (fun _ body -> Some (decoded codec.of_json body |> Result.map prism.inject));
          };
    }

  let json_with_headers ~status ?description ?(headers = []) ?discriminator (codec : (_, _) Codec.t)
    (prism : _ Prism.t) =
    {
      status;
      description;
      origin =
        Produced
          {
            content = Schema (codec.name, codec.schema);
            select =
              (fun r ->
                prism.project r |> Option.map @@ fun (sent, a) -> sent, Reply.Json (codec.to_json a));
            decode =
              (fun received body ->
                Some
                  (decoded codec.of_json body |> Result.map @@ fun a -> prism.inject (received, a)));
            documented_headers = headers;
            constructor = prism.constructor;
            discriminator;
          };
    }

  let unspecified_json ~status ?description (prism : _ Prism.t) =
    {
      status;
      description;
      origin =
        Produced
          {
            content = No_content;
            select = (fun r -> prism.project r |> Option.map @@ fun j -> [], Reply.Json j);
            documented_headers = [];
            constructor = prism.constructor;
            discriminator = None;
            decode = (fun _ body -> Some (decoded Fun.id body |> Result.map prism.inject));
          };
    }

  let raw ~status ?description (prism : _ Prism.t) =
    {
      status;
      description;
      origin =
        Produced
          {
            content = No_content;
            select =
              (fun r ->
                prism.project r |> Option.map @@ fun (headers, body) -> headers, Reply.Raw body);
            documented_headers = [];
            constructor = prism.constructor;
            discriminator = None;
            decode = (fun headers body -> Some (Ok (prism.inject (headers, body))));
          };
    }

  let outside ?description ~status () = { status; description; origin = Outside }

  let errors ?(without_body = []) ?discriminator (codec : (_, _) Codec.t) ~status
    (prism : _ Prism.t) documented =
    documented
    |> List.map @@ fun (code, description) ->
       let description = Some description in
       let select r =
         Option.bind (prism.project r) (fun e -> if status e = code then Some e else None)
       in
       if List.mem code without_body then
         {
           status = code;
           description;
           origin =
             Produced
               {
                 content = No_content;
                 select = (fun r -> select r |> Option.map @@ fun _ -> [], Reply.Empty);
                 documented_headers = [];
                 constructor = prism.constructor;
                 discriminator = None;
                 decode = (fun _ _ -> None);
               };
         }
       else
         {
           status = code;
           description;
           origin =
             Produced
               {
                 content = Schema (codec.name, codec.schema);
                 select =
                   (fun r -> select r |> Option.map @@ fun e -> [], Reply.Json (codec.to_json e));
                 documented_headers = [];
                 constructor = prism.constructor;
                 discriminator;
                 decode =
                   (fun _ body ->
                     match decoded codec.of_json body with
                     | Ok e when status e = code -> Some (Ok (prism.inject e))
                     | Ok _ -> None
                     | Error _ as malformed -> Some malformed);
               };
         }
end

type segment = Lit of string | Param of string
type header = { name : string; value : string; description : string option }

type ('q, 'r, 'd) t = {
  meth : meth;
  template : string;
  segments : segment list;
  hidden : bool;
  headers : header list;
  tags : string list;
  summary : string option;
  operation_id : string option;
  description : string option;
  provide : ('q, 'q, unit, unit, 'd) Provide.t;
  responses : ('r, 'd) Response.case list;
}

let parse_template template =
  template |> String.split_on_char '/'
  |> List.filter (fun s -> s <> "")
  |> List.map @@ fun s ->
     let n = String.length s in
     if n >= 2 && s.[0] = '{' && s.[n - 1] = '}' then Param (String.sub s 1 (n - 2)) else Lit s

(* Either every case of a status with a body names its value of one property, with a named codec,
   or none does: the document maps each value to a component, and generators guess from schema
   names for whatever a mapping leaves out. *)
let check_discriminators ~meth ~template responses =
  let refuse status reason =
    invalid_arg
      (Printf.sprintf "the discriminator of %d in %s %s: %s" status (meth_to_string meth) template
         reason)
  in
  let bodies =
    responses
    |> List.filter_map (fun (c : (_, _) Response.case) ->
      match c.origin with
      | Produced { content = Schema (name, _); discriminator; _ } ->
        Some (c.status, name, discriminator)
      | Produced { content = No_content; _ } | Outside -> None)
  in
  bodies
  |> List.map (fun (status, _, _) -> status)
  |> List.sort_uniq compare
  |> List.iter @@ fun status ->
     let cases = bodies |> List.filter (fun (s, _, _) -> s = status) in
     match List.find_map (fun (_, _, d) -> d) cases with
     | None -> ()
     | Some (property, _) ->
       cases
       |> List.fold_left
            (fun seen (_, name, d) ->
              match d, name with
              | None, _ -> refuse status "some cases have none"
              | Some (p, _), _ when p <> property -> refuse status "the properties differ"
              | Some _, None -> refuse status "a case without a named codec"
              | Some (_, value), Some name -> (
                match List.assoc_opt value seen with
                | Some known when known <> name ->
                  refuse status ("the value " ^ value ^ " stands for two schemas")
                | Some _ | None -> (value, name) :: seen))
            []
       |> ignore

let make ~meth template ?(hidden = false) ?(headers = []) ?(tags = []) ?summary ?description
  ?operation_id provide ~responses =
  let segments = parse_template template in
  let in_template = segments |> List.filter_map (function Param p -> Some p | Lit _ -> None) in
  let provided =
    provide.Provide.parameters
    |> List.filter_map (fun (p : Provide.parameter) -> if p.in_ = `Path then Some p.name else None)
  in

  if not (String.starts_with ~prefix:"/" template) then
    invalid_arg ("the path template " ^ template ^ " does not start with /");

  if List.length (List.sort_uniq compare in_template) <> List.length in_template then
    invalid_arg ("the path template " ^ template ^ " names a parameter twice");

  if List.sort compare in_template <> List.sort compare provided then
    invalid_arg ("path parameters of " ^ template ^ " do not match its template");

  (* The body states are the interface's; the endpoint keeps the provider without them. *)
  let provide = { provide with Provide.resolve = provide.Provide.resolve } in

  if responses = [] then invalid_arg (template ^ " declares no response");
  check_discriminators ~meth ~template responses;

  {
    meth;
    template;
    segments;
    hidden;
    headers;
    tags;
    summary;
    operation_id;
    description;
    provide;
    responses;
  }

module type SPEC = sig
  type request
  type result
  type body
  type doc

  val meth : meth
  val path : string
  val hidden : bool
  val headers : header list
  val tags : string list
  val summary : string option
  val description : string option
  val operation_id : string option
  val provide : (request, request, Provide.body_unread, body, doc) Provide.t
  val responses : (result, doc) Response.case list
end

module Defaults = struct
  let hidden = false
  let headers = []
  let tags = []
  let summary = None
  let description = None
  let operation_id = None
end

module type S = sig
  type request
  type result
  type doc

  val endpoint : (request, result, doc) t
end

module Make (Spec : SPEC) = struct
  let endpoint =
    make ~meth:Spec.meth Spec.path ~hidden:Spec.hidden ~headers:Spec.headers ~tags:Spec.tags
      ?summary:Spec.summary ?description:Spec.description ?operation_id:Spec.operation_id
      Spec.provide ~responses:Spec.responses
end

let meth t = t.meth
let template t = t.template

(* Without a [valid] of its own, a parameter takes the segment as it arrives, so that the
   endpoints that do not ask for more route exactly as before. *)
let param_value t name segment =
  match List.assoc_opt name t.provide.Provide.path_checks with
  | None -> if Path.valid segment then Some segment else None
  | Some valid -> Path.decoded ~valid segment

let params t path =
  let rec go segments path =
    match segments, path with
    | [], [] -> Some []
    | [], _ :: _ | _ :: _, [] -> None
    | Lit lit :: rest, x :: xs -> if String.equal lit x then go rest xs else None
    | Param name :: rest, x :: xs ->
      param_value t name x
      |> Fun.flip Option.bind @@ fun v -> go rest xs |> Option.map @@ fun ps -> (name, v) :: ps
  in
  go t.segments path

let segment t name value =
  match List.assoc_opt name t.provide.Provide.path_checks with
  | None when Path.valid value -> Ok value
  | None ->
    Error (Printf.sprintf "%s must contain only letters, digits, '_' and '-', got %S" name value)
  | Some valid ->
    let encoded = Path.percent_encoded value in
    if Path.decoded ~valid encoded = Some value then
      Ok encoded
    else
      Error (Printf.sprintf "%s: the server does not accept %S in the path" name value)

let with_headers t (reply : Reply.t) =
  { reply with headers = reply.headers @ List.map (fun (h : header) -> h.name, h.value) t.headers }

let resolve t request = Provide.resolve t.provide request |> Result.map_error (with_headers t)
let encode t q = Provide.encode t.provide q

let reply t r =
  match
    t.responses
    |> List.find_map @@ fun (c : (_, _) Response.case) ->
       match c.origin with
       | Produced p ->
         p.select r
         |> Option.map @@ fun (headers, body) -> Reply.{ status = c.status; headers; body }
       | Outside -> None
  with
  | Some reply -> with_headers t reply
  | None -> failwith ("no response case matches the result of " ^ t.template)

(* The first case of the status that decodes wins; failing that, the first failure. *)
let decode t ~status ~headers body =
  let rec first = function
    | [] -> Error `Undeclared
    | Ok r :: _ -> Ok r
    | Error reason :: rest -> (
      match first rest with Ok r -> Ok r | Error _ -> Error (`Malformed reason))
  in
  t.responses
  |> List.filter_map (fun (c : (_, _) Response.case) ->
    match c.origin with
    | Produced p when c.status = status -> p.decode headers body
    | Produced _ | Outside -> None)
  |> first

type common = {
  status : int;
  description : string;
  scope : [ `Every_operation | `Operations_with_body ];
}

module Meta = struct
  type schema = { name : string option; schema : Yojson.Safe.t }

  type parameter = Provide.parameter = {
    name : string;
    in_ : [ `Path | `Query | `Header | `Cookie ];
    required : bool;
    description : string option;
    schema : Yojson.Safe.t;
    example : Yojson.Safe.t option;
  }

  type body = { schema : schema; content_type : string }

  type case = {
    status : int;
    description : string option;
    content : schema option;
    headers : (string * string) list;
    outside : bool;
    constructor : string option;
    discriminator : (string * string) option;
  }

  type endpoint = {
    meth : meth;
    template : string;
    segments : [ `Lit of string | `Param of string ] list;
    hidden : bool;
    headers : header list;
    tags : string list;
    summary : string option;
    operation_id : string option;
    description : string option;
    security : string list list;
    parameters : parameter list;
    request_body : body option;
    responses : (int * string option) list;
    rejections : (int * schema) list;
    cases : case list;
  }

  let schema (name, schema) = { name; schema }

  let case (c : (_, _) Response.case) =
    match c.origin with
    | Outside ->
      {
        status = c.status;
        description = c.description;
        content = None;
        headers = [];
        outside = true;
        constructor = None;
        discriminator = None;
      }
    | Produced p ->
      {
        status = c.status;
        description = c.description;
        content =
          (match p.content with Schema (name, s) -> Some (schema (name, s)) | No_content -> None);
        headers = p.documented_headers;
        outside = false;
        constructor = p.constructor;
        discriminator = p.discriminator;
      }

  let of_endpoint (t : (_, _, complete) t) =
    {
      meth = t.meth;
      template = t.template;
      segments = t.segments |> List.map (function Lit s -> `Lit s | Param p -> `Param p);
      hidden = t.hidden;
      headers = t.headers;
      tags = t.tags;
      summary = t.summary;
      operation_id = t.operation_id;
      description = t.description;
      security = t.provide.security;
      parameters = t.provide.parameters;
      request_body =
        t.provide.request_body
        |> Option.map (fun ({ name; schema = s; content_type } : Provide.body) ->
          { schema = schema (name, s); content_type });
      responses = t.provide.responses;
      rejections = t.provide.rejections |> List.map (fun (status, named) -> status, schema named);
      cases = List.map case t.responses;
    }
end
