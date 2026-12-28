let validate x = 
  let digs = 
    let rec go = function | 0 -> [] | n -> (n mod 10) :: go (n / 10)
    in List.rev (go x)
  in
  let sum = digs 
    |> List.map (fun x -> Float.pow (float_of_int x) (float_of_int (List.length digs)) |> int_of_float) 
    |> List.fold_left (+) 0 
  in
  sum = x
    