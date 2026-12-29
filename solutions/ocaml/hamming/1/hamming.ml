type nucleotide = A | C | G | T

let hamming_distance a b = 
  try 
    List.combine a b
    |> List.fold_left (fun acc (a, b) -> acc + Bool.to_int (a <> b)) 0 
    |> Result.ok
  with | Invalid_argument _ -> Error "strands must be of equal length"
  
  
