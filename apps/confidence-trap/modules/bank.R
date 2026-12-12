confidence_version <- "Arithmetic and probability bank 1.0"
confidence_levels <- seq(50L, 100L, 10L)
confidence_bank <- data.frame(
  id = sprintf("ct-%02d", 1:12),
  question = c(
    "What is 15% of 80?",
    "Three independent fair coin flips are made. What is the chance of seeing at least one head?",
    "What is the median of 2, 5, 7, 9 and 20?",
    "Four independent fair coin flips are made. What is the chance of exactly two heads?",
    "A bag holds three red and two blue tokens. You draw two without replacement. What is the chance both are red?",
    "If every trial has a 1% chance of success, how many successes are expected across 1,000 trials?",
    "A rectangle gets 20% wider and keeps its height. What multiple of the original area is its new area?",
    "Three students average 10 points and seven students average 20 points. What is their combined average?",
    "A fair six-sided die landed on an even number. What is the chance it landed on 4?",
    "A chance falls from 20% to 10%. By how many percentage points did it fall?",
    "What is one third of three quarters?",
    "Two independent events each have a 50% chance. What is the chance that at least one occurs?"
  ),
  a = c("12", "3 in 8", "7", "4 in 16", "3 in 10", "100", "1.2", "15 points", "1 in 3",
    "50 percentage points", "1 in 4", "50%"),
  b = c("15", "7 in 8", "8.6", "6 in 16", "9 in 25", "10", "1.44", "17 points", "1 in 6",
    "10 percentage points", "1 in 7", "75%"),
  key = rep(c("a", "b"), 6L),
  explanation = c(
    "Multiply 80 by 0.15 to get 12.",
    "All tails has chance (1/2)^3 = 1/8. The complement is 7/8.",
    "The third sorted value is 7. The arithmetic mean is 8.6.",
    "Six of the sixteen equally likely sequences contain exactly two heads.",
    "The first draw has probability 3/5 and the second then has probability 2/4. Their product is 3/10.",
    "The expectation is 1,000 times 0.01, which equals 10 successes.",
    "Area is width times height. Only the width changes, so the multiplier is 1.2.",
    "The combined total is 3 × 10 + 7 × 20 = 170 points. Divide by 10 for an average of 17.",
    "Given an even roll, 2, 4 and 6 are equally likely. Only 4 matches.",
    "Subtract 10 from 20 to get 10 percentage points. The relative drop is 50%.",
    "Multiply 1/3 by 3/4 to get 1/4.",
    "The chance neither occurs is (1/2)^2 = 1/4. Its complement is 3/4."
  )
)
