let egg_count number = 
  let rec go acc = function 
    | 0 -> acc 
    | x -> 
      let bit = x land 1 in
      let x = x lsr 1 in
      go (acc+bit) x
  in go 0 number
