# Applying custom HiGHS options

As part of development, you may wish to directly set custom options for the HiGHS solver. Note that
while some of these options will not affect results of simulations (e.g. to enable console logging
for HiGHS), as we cannot guarantee this for all options, in order to use this feature, you have to
set `please_give_me_broken_results = true` in your [`model.toml` file][model.toml].

You can change any of the options exposed by the HiGHS solver; for more information, see [the HiGHS
documentation][highs-opts].

You can set options to be applied to all optimisations, just dispatch or just appraisal:

- **Dispatch** options apply to the full-system dispatch optimisation, which is only run in the base
  year to obtain seed prices.
- **Appraisal** options apply to the optimisations solved by agents when selecting assets, for all
  agent types (the `portfolio` agent optimisation, the `population` agent appraisal and the
  `competitive` agent mini-dispatch).

Here is an example:

```toml
please_give_me_broken_results = true
milestone_years = [2020, 2030, 2040]

# These options are applied to all optimisations
[highs.global_options]
# These two options are required to be enabled to log to console
log_to_console = true
output_flag = true

# These ones are just applied to base-year dispatch
[highs.dispatch_options]
# Increase to higher than default
primal_feasibility_tolerance = 10e-6

# These ones are just applied to agent optimisations
[highs.appraisal_options]
optimality_tolerance = 10e-6
```

[model.toml]: ../file_formats/input_files.md#model-parameters-modeltoml
[highs-opts]: https://ergo-code.github.io/HiGHS/stable/options/definitions/
