let ( ** ) = Float.pow
let dist x y = Float.sqrt ((x ** 2.0) +. (y ** 2.0))
let score (x: float) (y: float): int = 
  let d = dist x y in
    if d <= 1.0 then 10
    else if d <= 5.0 then 5
    else if d <= 10.0 then 1
    else 0

  