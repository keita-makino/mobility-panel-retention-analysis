# NULL lets every row through this stage if it passed the preceding stages.
# A configured function takes the input data frame and returns one TRUE or
# FALSE per row. It must decide how to handle missing source values.
list(
  started = NULL,
  reached = NULL,
  passed_screens = NULL
)
