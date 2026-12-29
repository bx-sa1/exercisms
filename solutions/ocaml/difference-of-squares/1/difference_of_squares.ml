let square_of_sum n = 
  let rec go = function | 0 -> 0 | n -> n + go (n-1) in
  go n * go n

let sum_of_squares n = 
  let rec go = function | 0 -> 0 | n -> (n*n) + go (n-1)
  in go n

let difference_of_squares n =
  square_of_sum n - sum_of_squares n
