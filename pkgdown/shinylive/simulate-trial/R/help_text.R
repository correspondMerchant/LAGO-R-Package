# All the explanations of the page, in one place. Each input and each result
# has a short help line and a longer note. simulate-trial-tests/testthat/test-app.R checks
# that every input and result of the page has its text.

help_intro <- c(
  "A LAGO (Learn-As-you-GO) trial runs in stages. After each stage, it looks at the data so far and recommends the package of intervention components for the next stage: the cheapest package expected to reach your outcome goal. At the end, it tests whether the package works, using the data of all stages.",
  "This page simulates such a trial many times before it starts, under guesses you give about how well each component works. In each simulated trial, the page draws the centers and patients, delivers the packages, draws the outcomes, and makes each recommendation with the same function a real LAGO analysis uses, lago_optimization() of the LAGOtrials R package. Because the page knows the truth it simulated from, it can tell how often the trial finds an effect, how good its recommended package really is, and how it compares with a fixed design that keeps the stage-1 package to the end.",
  "Use it to plan: the number of stages, centers and patients, the stage-1 package, and the goals. The Compare designs tab runs several designs side by side. The numbers are only as good as your guesses, so the What if tab runs your design again with each guess changed. It is not a sample size calculation for a protocol.",
  "Everything runs in your browser. Nothing you enter leaves your computer."
)

help_how <- c(
  "Draw the centers of stage 1. Each center gets a center characteristic (if you use one) and a random effect, which makes some centers do better than others for reasons the trial does not measure. The ICC sets how large these differences are.",
  "Assign the centers to the arms. A share of the centers, the control fraction, gets no intervention. The others get the stage-1 package, or one of the stage-1 groups.",
  "Deliver the package. A center may not deliver exactly what it was asked to. The delivery variation sets how far it strays.",
  "Draw the outcome of each patient from the truth you gave: the control rate, the effect of each component, the center characteristic, the center's random effect, and any period effect.",
  "Recommend the next package. The page calls lago_optimization() on the data of the stages so far, with your bounds, costs and goals, as a real LAGO analysis would.",
  "Repeat for each later stage, with new centers that get the recommended package.",
  "Analyze the whole trial. The page runs the final tests on the data of all stages, and makes the final recommendation.",
  "Run the fixed design on the same centers and patients, with the stage-1 packages kept in every stage, so the two designs differ only in what LAGO learned. When a later stage's intervention centers do not split evenly among the stage-1 groups, each run gives the leftover centers to groups at random.",
  "Run the null runs: the same trial with no effect of any component, to check how often each test finds an effect that is not there."
)

help_glossary <- list(
  "Stage" = "One round of the trial. After each stage but the last, the trial learns from the data and updates the package.",
  "Center" = "A clinic, hospital or other site that enrolls patients. Each center takes part in one stage.",
  "Component" = "One part of the intervention that can be given in different amounts, such as the number of coaching visits.",
  "Package" = "The amount of each component a center is asked to deliver.",
  "Recommended and delivered package" = "The recommended package is what the trial asks centers to do. The delivered package is what they really do, which can differ.",
  "Control center" = "A center that gets no intervention. The trial compares the other centers with these.",
  "ICC (intracluster correlation)" = "How alike the patients of one center are. When patients of a center are alike, each center adds less information than its number of patients suggests.",
  "Marginal and conditional outcome" = "The marginal outcome is averaged over centers, as an observed rate is. The conditional outcome is that of a typical center, whose random effect is 0. They are the same when the ICC is 0.",
  "Outcome goal" = "The success rate (or mean) the recommended package should reach.",
  "Power goal" = "An optional goal for the chance that the final test finds an effect. With it, the trial may recommend a stronger package.",
  "Power" = "The chance that the final test finds that the package works, when it does.",
  "Type I error" = "The chance that a test finds an effect that is not there.",
  "MC standard error" = "How much a simulated result could move if the simulation ran again with another seed. It shrinks as you add runs.",
  "Oracle (best package)" = "The cheapest package that really reaches the goal. The simulation knows it, because it knows the truth. A real trial does not.",
  "Shrinking" = "What the package does when the data suggest that no package within the bounds reaches the goal: it moves the recommendation back toward the package of the stage before. For the stage 2 recommendation and the fixed design, that is the stage-1 package, or the average of the stage-1 groups.",
  "Fixed design" = "A trial with the same centers and patients that keeps the stage-1 packages to the end, without learning. Its later stages repeat the stage-1 groups in the same proportions, with the control fraction of the LAGO trial or, if you choose, of stage 1."
)

# Help for each input: a short line under it, and a longer note.
help_inputs <- list(
  preset = list(
    label = "Start from an example",
    help = "Fills in every setting from a worked example. You can change anything after.",
    more = "The power goal paper example is Scenario 1a of Bing, Spiegelman and Lok (2025), so you can compare with its results. The other examples show a trial with more centers and an ICC, and a continuous outcome."
  ),
  outcome_type = list(
    label = "Outcome type",
    help = "Binary: each patient succeeds or not, such as a safe birth. Continuous: a measurement, such as a fall in blood pressure.",
    more = "For a binary outcome the effects are odds ratios. For a continuous outcome they are changes in the mean. Higher outcomes are better on this page."
  ),
  control_outcome = list(
    label = "Control rate (or mean)",
    help = "The outcome at a center with no intervention, averaged over centers. For example, 0.50 for a binary outcome. Use an observed rate if you have one.",
    more = "With an ICC above 0, the page works out the intercept so that the average over centers is this value. With a center characteristic, it is the rate at a center with the average value of the characteristic, not the average over centers with different values."
  ),
  n_components = list(
    label = "Number of components",
    help = "How many parts the intervention package has. The page allows up to 3, to keep a run short in the browser.",
    more = "Each component gets a name, an effect, bounds, a cost and a stage-1 amount below."
  ),
  comp_name = list(
    label = "Name",
    help = "A short name for the component, such as visits.",
    more = "Use letters, numbers and underscores. The name labels the results. A few names, such as center or cost, are taken by the analysis, and the page asks for another."
  ),
  comp_effect = list(
    label = "Effect per unit",
    help = "For a binary outcome, the odds ratio for one more unit: 1 means no effect, 1.2 means 20% higher odds. For a continuous outcome, the change in the mean for one more unit.",
    more = "This is your guess of the true effect at a typical center. The truth card shows what it implies for the success rate."
  ),
  comp_lower = list(
    label = "Lower bound",
    help = "The smallest amount of the component the recommendation may use.",
    more = "Set it to the stage-1 amount if the package should never be weaker than at the start, which can help when the stage-1 data are noisy (Bui and others 2026)."
  ),
  comp_upper = list(
    label = "Upper bound",
    help = "The largest amount of the component the recommendation may use.",
    more = "The recommendation always stays within the bounds."
  ),
  comp_cost = list(
    label = "Cost",
    help = "For linear costs, the cost of one unit. For cubic costs, the coefficients c0, c1, c2, c3 of c0 + c1 x + c2 x^2 + c3 x^3, as the Cost designer makes them.",
    more = "Only the differences between packages matter, so a fixed cost per center does not change the recommendation."
  ),
  comp_stage1 = list(
    label = "Stage-1 amount",
    help = "The amount every intervention center of stage 1 delivers, when all of them start with one package.",
    more = "With one package, stage 1 cannot tell the components apart. Use stage-1 groups instead, unless there is only one component."
  ),
  comp_delivery_sd = list(
    label = "Delivery variation (SD)",
    help = "How far the amount a center really delivers strays from what it was asked, as a standard deviation. 0 means it delivers exactly what was asked.",
    more = "No center delivers less than 0. A component asked at 0 is not delivered at all."
  ),
  cost_type = list(
    label = "Cost type",
    help = "Linear: each unit costs the same. Cubic: the cost per unit can rise or fall with the amount.",
    more = "The cubic cost of the power goal paper example has economies of scale."
  ),
  use_characteristic = list(
    label = "Use a center characteristic",
    help = "A feature of a center that changes its outcome, such as its size or its distance to a hospital.",
    more = "The analysis adjusts for it, and the recommendation is made for a center with the target value."
  ),
  char_mean = list(
    label = "Characteristic: mean",
    help = "The average value of the characteristic over centers.",
    more = "The centers' values are drawn from a normal distribution with this mean and SD."
  ),
  char_sd = list(
    label = "Characteristic: SD",
    help = "How much the characteristic varies between centers.",
    more = "It must be above 0. A characteristic that is the same in every center cannot be told apart from the control rate: turn the characteristic off instead."
  ),
  char_effect = list(
    label = "Characteristic: effect per unit",
    help = "For a binary outcome, the odds ratio for one more unit of the characteristic. For a continuous outcome, the change in the mean.",
    more = "1 (or 0 for a continuous outcome) means the characteristic has no effect."
  ),
  icc = list(
    label = "ICC",
    help = "How alike the patients of one center are, from 0 to 1. Values of 0.01 to 0.10 are common in cluster trials. A higher ICC means each center adds less information.",
    more = "For a binary outcome, this is the ICC on the outcome scale at the control rate, the scale cluster trial papers report. The truth card also shows it on the latent scale. With a center characteristic, centers also differ through it, and the ICC covers only the differences the trial does not measure."
  ),
  trend = list(
    label = "Change per stage",
    help = "A change in the outcome from one stage to the next that has nothing to do with the intervention, such as a trend over time. For a binary outcome an odds ratio per stage, 1 for none. For a continuous outcome a change in the mean, 0 for none.",
    more = "The page grades every recommendation at the stage-1 level of the outcome, so the goal means the same in every stage. With Adjust the analysis for stage ticked, the recommendation is made for that level too. Without it, the model cannot see the trend and mixes the stages, so its recommendations can miss the goal, and the page warns you."
  ),
  adjust_period = list(
    label = "Adjust the analysis for stage",
    help = "Adds a period effect for each stage to the model behind the recommendations and the tests of the components, as a protocol that expects a trend would.",
    more = "It is part of the design, not of the truth: you can see what happens when the analysis ignores a trend that is there, or adjusts for one that is not. The center-level test always compares arms within each stage. The power goal paper example does not adjust, as in the paper."
  ),
  residual_sd = list(
    label = "Residual SD",
    help = "How much patients of the same center differ from each other, for a continuous outcome.",
    more = "Together with the ICC, it sets how much centers differ."
  ),
  stages = list(
    label = "Stages",
    help = "How many times the trial learns and updates the package. 2 or 3 is usual.",
    more = "The design overview of Spiegelman and others (2026) says 2 to 3 stages have been used in practice."
  ),
  centers = list(
    label = "Centers per stage",
    help = "How many centers take part in each stage, one number per stage, such as 10, 20. One number is used for every stage.",
    more = "The center-level test treats each center as one observation, so with few centers it has little power. Its degrees of freedom (Bell and McCaffrey 2002) are often well below the number of centers, more so when few centers carry the information, such as a stage 1 with few control centers."
  ),
  patients = list(
    label = "Patients per center",
    help = "How many patients each center enrolls, one number per stage, such as 50, 200.",
    more = "With an ICC above 0, more patients per center help less than more centers."
  ),
  control_fraction = list(
    label = "Control fraction",
    help = "The share of the centers of each stage that get no intervention, one number per stage, such as 0.5. Every stage needs at least one control center.",
    more = "The package's power goal assumes the next stage splits its centers evenly between the arms."
  ),
  stage1_mode = list(
    label = "Stage-1 packages",
    help = "One package for every intervention center, or groups of centers that start with different packages (a factorial start).",
    more = "Groups let stage 1 tell the components apart, which a single package cannot."
  ),
  stage1_groups = list(
    label = "Stage-1 groups",
    help = "One line per group: the amount of each component, then the number of centers, separated by commas. For example 1, 0, 1 means component 1 at 1, component 2 at 0, for 1 center.",
    more = "The numbers of centers must be whole numbers that add up to the intervention centers of stage 1. The fixed design keeps these groups in every stage, in the same proportions. When a later stage's centers do not split evenly, each run gives the leftover centers to groups at random, and the page warns you."
  ),
  confounding = list(
    label = "Confounding by indication",
    help = "How strongly centers that do better anyway also deliver more, from 0 (not at all) to 0.9.",
    more = "It links the delivery variation to the center's random effect, which the analysis cannot see. It biases the effect estimates and the recommendation, and the page shows by how much. It needs an ICC and a delivery variation above 0 (Bui and others 2026)."
  ),
  fixed_comparator = list(
    label = "Fixed design to compare with",
    help = "Same control fraction as LAGO: the fixed design's later stages have LAGO's control centers, and the stage-1 groups on the others. Stage 1 repeated: they also keep stage 1's control fraction.",
    more = "With the same control fraction, the two designs differ only in the packages, so the difference is what LAGO learned. Stage 1 repeated is the comparator of the power goal paper, so the paper example uses it. Both use the same centers and patients as LAGO, and the same random order of the centers to pick the controls."
  ),
  outcome_goal = list(
    label = "Outcome goal",
    help = "The success rate (or mean) the recommended package should reach, such as 0.90.",
    more = "The recommendation is the cheapest package expected to reach it at the target center."
  ),
  use_power_goal = list(
    label = "Use a power goal",
    help = "Also ask the recommendation to give the final test a chance of finding an effect, such as 0.80. Binary outcomes only.",
    more = "With a power goal, the recommendation may choose a stronger package than the outcome goal needs, so the trial is less likely to end without a significant result (Bing, Spiegelman and Lok 2025)."
  ),
  power_goal = list(
    label = "Power goal",
    help = "The chance you want the final test to have of finding an effect.",
    more = "The package plans for a two-arm z test at the 5% level. With an ICC above 0, it widens that test's variance by the design effect of the ICC, which the page gives it at its true value. The results show the power each test really gets. With an ICC above 0, the package needs at least 2 control and 2 intervention centers in stage 1."
  ),
  power_goal_approach = list(
    label = "Power goal approach",
    help = "Unconditional plans for the whole trial. Conditional plans given the stage-1 data. Unconditional gives more power at a higher cost.",
    more = "The power goal paper suggests the unconditional approach for small samples or high power goals."
  ),
  target_z = list(
    label = "Target characteristic value",
    help = "The value of the center characteristic the recommendation is made for. Blank means the average center.",
    more = "The best package and the true outcome of each recommendation are computed at this value too."
  ),
  n_runs = list(
    label = "Runs",
    help = "How many trials to simulate under your guesses. More runs give more precise results, and take longer.",
    more = "Each run takes about 1 to 3 seconds in the browser. With 100 runs, a power of 70% has an MC standard error of about 4.6 points. Add runs to make it smaller."
  ),
  n_null = list(
    label = "Null runs",
    help = "How many trials to simulate with no effect at all, to check that the tests do not find effects that are not there.",
    more = "Null runs are faster, as they skip the final recommendation. With 200 null runs, the page flags only large excesses: a test whose type I error is twice its level is flagged about a third of the time. Use 500 or more to check more closely. A claim about type I error for a protocol needs many more runs, such as 10,000, which is better run in R."
  ),
  seed = list(
    label = "Seed",
    help = "A number that fixes the random draws, so the same seed gives the same results.",
    more = "Each run has its own draws, so adding runs later gives the same results as asking for them at once."
  ),
  success_margin = list(
    label = "Success margin",
    help = "How far below the goal the final package may fall and still count as a success, such as 0.02.",
    more = "Used in P(success). 0 means the final package must really reach the goal. Even a recommendation that is right on average falls just below the goal about half the time, so with a margin of 0 P(success) is at most about half the power. The results also show P(success) at a few other margins."
  ),
  cmp_name = list(
    label = "Name of the design",
    help = "A short name for the current design, such as 20 centers.",
    more = "The name labels the design in the comparison and in the report. The first design you save is the one the others are compared with."
  ),
  cmp_runs = list(
    label = "Runs per design",
    help = "How many trials to simulate for each saved design.",
    more = "Each run takes about 1 to 3 seconds in the browser, for each design. If you raise the number and run again, the page keeps the runs it has and adds to them. Runs of the Simulate tab with the same settings count too."
  ),
  wi_guesses = list(
    label = "Guesses to change",
    help = "Each one runs twice, once in each direction. The others stay at your guesses.",
    more = "The design, the bounds, the costs and the goals stay the same, as they would in a real trial that starts from a wrong guess. An ICC of 0 only goes up."
  ),
  wi_runs = list(
    label = "Runs per set of guesses",
    help = "How many trials to simulate for your guesses, and for each change to them.",
    more = "Each run takes about 1 to 3 seconds in the browser. With all guesses chosen there are 7 sets (9 for a continuous outcome), so 50 runs each can take 10 minutes or more. If you raise the number and run again, the page keeps the runs it has."
  ),
  wi_effects = list(
    label = "Effects off by (%)",
    help = "How much weaker, and how much stronger, every component could be.",
    more = "All components change together. For a binary outcome the change is on the log odds ratio, so 25% weaker turns an odds ratio of 2 into 1.68."
  ),
  wi_icc = list(
    label = "ICC off by",
    help = "The amount to add to your ICC, and to take away from it.",
    more = "The ICC is often the hardest number to guess. If the trial has a power goal, it still plans with your first guess of the ICC, as a real trial would."
  ),
  wi_control = list(
    label = "Control rate or mean off by",
    help = "The amount to add to the control rate (or mean), and to take away from it, such as 0.05.",
    more = "The effects of the components stay the same, so a lower control rate makes the goal harder to reach when a higher outcome is better."
  ),
  wi_residual_sd = list(
    label = "Residual SD off by (%)",
    help = "How much larger, and how much smaller, the spread between patients could be.",
    more = "With the same ICC, a larger residual SD also makes the centers differ more."
  )
)

# Help for each result.
help_results <- list(
  compare = list(
    label = "The designs side by side",
    help = "Power is for the center-level test (primary). The change in power is from the first design, in percentage points, paired run by run. A change smaller than about 2 of its MC standard errors can be chance. P(success) uses the success margin of the Simulate tab. Number after \u00b1: MC standard error."
  ),
  what_if = list(
    label = "The design under other guesses",
    help = "Power is for the center-level test (primary). Each change is from your guesses, in percentage points, paired run by run. In the plot, the line around each point is 2 MC standard errors to each side. A line that crosses 0 means the change can be chance. With several changes, a line can also miss 0 by chance alone, so the words use a stricter rule."
  ),
  power = list(
    label = "Power",
    help = "The share of simulated trials in which the final test found that the package works. Higher is better. 80% is a common target."
  ),
  type1 = list(
    label = "Type I error",
    help = "The share of null runs in which a test found an effect that is not there. The two-arm tests count only effects in the helpful direction, so theirs should be near 2.5%. The tests of the components count effects in either direction, so theirs should be at most 5%. A value marked too high is above its level by more than chance would explain (an exact binomial test, corrected for the number of values shown), so the test is likely not valid for your design."
  ),
  test_primary = list(
    label = "Center-level test (primary)",
    help = "Compares the average outcome of intervention and control centers, within each stage. It treats each center as one observation, so the ICC does not make it find too many effects. When every stage has the same control fraction, after rounding to whole centers, or the same number of patients per center, it is the usual t test with the number of centers, less the number of stages, less 1, degrees of freedom. Otherwise a stage with noisier centers would get the wrong weight, so it uses a robust standard error (HC2, with Bell-McCaffrey degrees of freedom), which keeps its level but has less power with few centers. The results say which one a design uses."
  ),
  test_cr2 = list(
    label = "Cluster-robust test of the components",
    help = "Tests whether any component has an effect, in either direction. Each component gets a t test with a standard error that allows for patients of one center being alike (CR2) and Bell-McCaffrey degrees of freedom, and the test finds an effect when any of them does after a Holm correction. Its type I error is at most 5%, and often 2 to 3%, so it is conservative."
  ),
  test_naive = list(
    label = "Naive two-arm test (package)",
    help = "The test the package reports and its power goal plans for. It counts every patient on their own, so it is valid only when the ICC is 0. With an ICC above 0 it finds too many effects."
  ),
  test_wald = list(
    label = "Naive test of the components",
    help = "The usual model-based test of the components, in either direction, with every patient counted on their own (a chi-square test). Like the naive two-arm test, it is valid only when the ICC is 0."
  ),
  lago_minus_fixed = list(
    label = "LAGO minus fixed",
    help = "The difference between LAGO and the fixed design, run on the same centers and patients, with the MC standard error of that difference."
  ),
  success = list(
    label = "P(success)",
    help = "The share of trials in which the primary test found an effect AND the final recommended package really reaches the goal, less the success margin."
  ),
  success_margins = list(
    label = "P(success) at other margins",
    help = "Even a final package that is right on average falls just below the goal about half the time, so P(success) with no margin is at most about half the power. The rows with a margin show how often the final package came within that distance of the goal."
  ),
  recommendations = list(
    label = "How good the recommendations are",
    help = "For each stage's recommended package and the final one: the true outcome it gives at the target center (its mean, and the range of the middle 95% of runs), how often it really reaches the goal, how much more it costs than the best package, and how often it was shrunk or failed. With small stages, the recommended package often falls short of the goal on average: the cheapest package under the estimates tends to lean on the component whose effect was overestimated. The shortfall shrinks as the stages grow."
  ),
  extra_cost = list(
    label = "Extra cost",
    help = "How much more the recommended package costs than the cheapest package that really reaches the goal. It can be below 0 when the package is cheaper because it falls short of the goal. It uses your costs as the package does, with the constant term of every component, so it can differ from the trial cost, which leaves out components planned at 0."
  ),
  shrunk = list(
    label = "Shrunk",
    help = "How often the data suggested that no package reaches the goal, so the recommendation moved back toward the package of the stage before (the stage-1 package, or the average of the stage-1 groups, for stage 2 and the fixed design)."
  ),
  power_goal_unreachable = list(
    label = "Power goal out of reach",
    help = "How often no package within the bounds was expected to give the power goal. In a real trial this is a sign to stop or to change the plan."
  ),
  failed = list(
    label = "Failed",
    help = "How often the package could not make the recommendation, for example because the model could not be fitted. The trial then keeps the package it had. A failed recommendation counts as not reaching the goal, and is left out of the true outcome and the extra cost."
  ),
  effects = list(
    label = "Effect estimates",
    help = "The estimates of each component's effect from the LAGO trial: their bias, their spread over runs, the model and cluster-robust standard errors, and how often the 95% interval covers the target. With an ICC above 0, the target is the effect averaged over centers, which is smaller than the effect at a typical center. The model SE counts every patient on their own, as the package does, so with an ICC above 0 it is too small and its coverage is below 95%. The cluster-robust SE allows for the ICC, and its interval uses t with Bell-McCaffrey degrees of freedom."
  ),
  trial_cost = list(
    label = "Trial cost",
    help = "The cost of the packages the intervention centers were asked to deliver, summed over the centers of all stages, in the units of your costs. The cost is per center, whatever its number of patients. Control centers, and components planned at 0, cost nothing. It does not count what the centers really delivered, nor any cost of running the trial itself. With the fixed design that repeats stage 1, a later stage can have a different number of intervention centers than LAGO's, and the difference includes their cost."
  ),
  middle_95 = list(
    label = "Middle 95%",
    help = "The true outcome of the package in the middle 95% of runs: 2.5% of runs were below the first number and 2.5% above the second. Its MC standard errors come from resampling the runs. Each end rests on few runs, so it needs more runs than the mean to be precise: with 100 runs, on 2 or 3."
  ),
  warnings = list(
    label = "Package warnings",
    help = "In how many simulated LAGO trials the package gave each kind of warning, the null runs included. A run counts once for each kind, even when more than one of its stages gave it. Many warnings that a component is not significant are normal with small stages."
  ),
  mcse = list(
    label = "MC standard error",
    help = "How much a result could move if you ran the simulation again with another seed. Add runs to make it smaller."
  ),
  truth_card = list(
    label = "What your guesses imply",
    help = "The true outcome of a few packages under your guesses, before anything runs: no intervention, each stage-1 package, every component at its upper bound, and the best package. Check that these look right before you run."
  )
)
