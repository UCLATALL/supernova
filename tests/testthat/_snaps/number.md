# it is labeled like a double

    Code
      str(number(1))
    Output
      dbl [1:1] 1.000
       @ digits      : int 3
       @ scientific  : logi FALSE
       @ leading_zero: logi TRUE

# the displayed number of digits after the decimal is fixed to user input

    Code
      number(1.1, 2)
    Output
      [1] 1.10

# it can be displayed in scientific notation

    Code
      number(1100, scientific = TRUE)
    Output
      [1] 1.1e+03

# leading zeroes can be trimmed

    Code
      number(0.05, leading_zero = FALSE)
    Output
      [1] .050

