let leap_year y = 
  if y mod 4 = 0 then 
    if y mod 100 = 0 then y mod 400 = 0 else true
  else false