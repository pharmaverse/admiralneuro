# Test 15: a value outside 0, 0.5, 1, 2, 3 triggers an error

    `memory` must contain only 0, 0.5, 1, 2, 3 or NA. Found: 0.7.

# Test 16: Personal Care rated 0.5 triggers an error

    `personal_care` cannot be 0.5. Personal Care is rated 0, 1, 2 or 3.

# Test 17: box score vectors of different lengths trigger an error

    All box score arguments must have the same length. Found lengths: 2, 1, 1, 1, 1, and 1.

# Test 18: non-numeric input triggers an error

    Argument `memory` must be a numeric vector, but it is a string.

