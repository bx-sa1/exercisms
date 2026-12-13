let span p s =
  let len = String.length s in
  let rec go i =
    if i < len && p s.[i] then go (i + 1) else i
  in
  let i = go 0 in
  (String.sub s 0 i, String.sub s i (len - i))

let encode s =
  let rec go = function
    | "" -> []
    | s ->
      let (run, rest) = span (fun x -> x = s.[0]) s in
      (String.length run, run.[0]) :: go rest
  in
  go s
  |> List.fold_left (fun acc (i, x) -> acc ^ (if i > 1 then string_of_int i else "") ^ String.make 1 x) ""

let decode s =
  let is_digit c = c >= '0' && c <= '9' in
  let is_alpha c = not @@ is_digit c in
  let rec parse_num i =
    if i >= String.length s then (None, i)
    else if is_digit s.[i] then
      let d = s.[i] in
      let (num, rest) = parse_num (i+1) in
      (Option.map (fun x -> String.make 1 d ^ x) num, rest)
    else (Some "", i)
  in
  let parse_char i = if is_alpha s.[i] then (Some s.[i], i+1) else (None, i) in
  let rec go i =
    if i >= String.length s then ""
    else let (num, rest) = parse_num i in
    let num = Option.bind num int_of_string_opt |> Option.value ~default:1 in
    let (c, rest) = parse_char rest in
    Option.fold ~none:"" ~some:(fun x -> String.make num x ^ go rest) c
  in
  go 0
