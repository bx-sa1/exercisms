let find xs i =
  let rec go low high =
    let mid = low + (high - low) / 2 in
    if high < low then Error "value not in array"
    else if xs.(mid) = i then Ok mid
    else if xs.(mid) < i then go (mid + 1) high
    else go low (mid - 1)
  in
  go 0 (Array.length xs - 1)
