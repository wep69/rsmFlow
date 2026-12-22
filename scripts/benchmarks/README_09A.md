# 09A: ADEMP protocol (initial frozen design)

- Aims: compare selection workflows for prediction of the true mean and maximizing a fitted surface on a declared cube; assess failures and computation time.
- Data-generating mechanisms: 80 scenarios (5 dimension/design combinations × 4 geometries × 2 noise SD levels × 2 variance patterns), unblocked complete fixed designs, five center runs. Gaussian errors. All candidate methods share each generated training dataset; evaluation is a deterministic common 9-level grid in the cube. Designs have unequal run counts and some cube locations are outside the convex hull. No equal-budget ranking claim is made.
- Estimands: mean response over the evaluation grid; analytic constrained true maximum and value. Saddle case has a unique constrained maximum because its positive-curvature coordinate has unequal endpoint values. No stationary point is treated as a maximum automatically.
- Methods: fixed quadratic, hierarchical partial F, AICc and BIC in default runner; optional AIC and PRESS. No held-out selection or tuning on evaluation truth. Baseline OLS is checked in tests with an independent formula.
- Performance: per-dataset grid RMSE, MAE, signed prediction bias, Euclidean optimum distance in coded units, regret, true mean at candidate maximum, fit rank, runtime and failure stage. Means and Monte Carlo SE are computed per scenario/method using valid outcomes, while failure rate retains every task. Zero estimated failure-rate MCSE at extreme observed rates is not evidence of zero true failure probability.

## Running in Windows 11 or Linux
Install the current snapshot using a functioning R library and `R CMD INSTALL`, then from the extracted source root execute:

```
Rscript scripts/VALIDATE_09A.R 2 validation_09a_pilot
```

Choose a new directory. Save the RDS plan before running subsets; its seeds permit replay and ordering changes. Changing the number of repetitions and rebuilding the plan changes seed assignment. The script writes a checkpoint per scenario, full task-level results, summary, session information and status. Failed rows are never silently discarded; nonzero exit status flags any failed task. The legacy SIMULATION_BATTERY.R is historical and unchanged; it does not substitute for the new paired benchmark.

For scientific results select repetitions using desired Monte Carlo precision. A proportion near 0.95 with 1000 replications has plug-in MCSE about 0.0069; worst case at 0.5 is 0.0158. Pilot two replications only assesses infrastructure. 09B will add misspecification, comparison on common valid tasks, and broader design/noise scenarios; 09D will handle coverage, which is not evaluated here. No R execution is claimed for this snapshot.

Reference: Morris TP, White IR, Crowther MJ (2019). Using simulation studies to evaluate statistical methods. Statistics in Medicine 38(11):2074–2102. https://doi.org/10.1002/sim.8086.
