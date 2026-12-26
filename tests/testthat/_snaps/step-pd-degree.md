# `prep()` requires at least one variable

    Code
      prep(rec, training = dat)
    Condition
      Error in `step_pd_degree()`:
      Caused by error in `check_name()`:
      ! `num` must be a whole number larger than or equal to 1, not the number 0.

# `prep()` checks names

    Code
      prep(rec2, training = dat2)
    Message
      New names:
      * `df_0` -> `df_0...3`
      * `mat_0` -> `mat_0...4`
      * `df_0` -> `df_0...5`
      * `mat_0` -> `mat_0...8`
      
      -- Recipe ----------------------------------------------------------------------
      
      -- Inputs 
      Number of variables by role
      predictor: 4
      
      -- Training information 
      Training data contained 1 data points and no incomplete rows.
      
      -- Operations 
      * 0, 1, 2-degree features from: <none> | Trained

