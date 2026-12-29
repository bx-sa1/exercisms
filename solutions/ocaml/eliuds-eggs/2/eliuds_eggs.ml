let rec egg_count = function
    | 0 -> 0
    | x -> (x land 1) + egg_count (x lsr 1)
