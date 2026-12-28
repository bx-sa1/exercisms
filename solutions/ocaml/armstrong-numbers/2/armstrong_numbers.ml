let rec validate x = 
  let digs = digits x in
  let sum = digs
    |> List.map (fun x -> x ** (List.length digs)) 
    |> List.fold_left (+) 0 
  in
  sum = x
and ( ** ) x y = if y = 0 then 1 else x * (x ** (y-1)) 
and digits: int -> int list = function | 0 -> [] | n -> (n mod 10) :: digits (n / 10)