# adjustment printing

    Code
      adjust_probability_threshold(tailor())
    Message
      
      -- tailor ----------------------------------------------------------------------
      A binary postprocessor with 1 adjustment:
      
      * Adjust probability threshold to 0.5.

---

    Code
      adjust_probability_threshold(tailor(), hardhat::tune())
    Message
      
      -- tailor ----------------------------------------------------------------------
      A binary postprocessor with 1 adjustment:
      
      * Adjust probability threshold to optimized value.

---

    Code
      fit(adjust_probability_threshold(tailor()), two_class_example, outcome = c(
        truth), estimate = c(predicted), probabilities = c(Class1, Class2))
    Message
      
      -- tailor ----------------------------------------------------------------------
      A binary postprocessor with 1 adjustment:
      
      * Adjust probability threshold to 0.5. [trained]

# adjust_probability_threshold() errors on multiclass data

    Code
      fit(tlr, .data = hpc_cv, outcome = obs, estimate = pred, probabilities = c(VF,
        F, M, L))
    Condition
      Error in `fit()`:
      ! A multiclass tailor is incompatible with `adjust_probability_threshold()`.

---

    Code
      fit(tlr, .data = hpc_cv, outcome = obs, estimate = pred, probabilities = c(VF,
        F))
    Condition
      Error in `fit()`:
      ! A multiclass tailor is incompatible with `adjust_probability_threshold()`.

---

    Code
      predict(tlr_fit, bad_new_data)
    Condition
      Error in `predict()`:
      ! `adjust_probability_threshold()` requires a binary `estimate` with 2 factor levels, not 3.

# adjust_probability_threshold() errors when appended to multiclass tailor

    Code
      fit(adjust_probability_threshold(adjust_probability_calibration(tailor(),
      "none"), 0.8), .data = hpc_cv, outcome = obs, estimate = pred, probabilities = c(
        VF, F, M, L))
    Condition
      Error in `fit()`:
      ! A multiclass tailor is incompatible with `adjust_probability_threshold()`.

---

    Code
      adjust_probability_threshold(tlr_mlt, 0.8)
    Condition
      Error in `adjust_probability_threshold()`:
      ! A multiclass tailor is incompatible with `adjust_probability_threshold()`.

