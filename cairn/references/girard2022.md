# girard2022

Citation: Girard, J. M. (2022). *mReliability wiki* [Pages on agreement indices; last edited 2022-11-13]. GitHub. https://github.com/jmgirard/mReliability/wiki
Read: on 2026-12-02, the pages "Agreement or accuracy", "Bennett et al.'s S score", "Scott's pi coefficient", "Krippendorff's alpha coefficient", "Gwet's gamma coefficient", and "Weighting scheme"; the rest is unread.

## Taken from it

- The generalized percent agreement for multiple raters, multiple categories, any weights, and missing data averages sum_k r_ik (r*_ik - 1) / (r_i (r_i - 1)) over the n' items coded by two or more raters, and Gwet (2014) generalized it this way ("Agreement or accuracy").
- The generalized S score uses chance agreement (1 / q^2) sum_kl w_kl ("Bennett et al.'s S score").
- The generalized pi coefficient uses chance agreement sum_kl w_kl pi_k pi_l with pi_k the mean of r_ik / r_i, and is what Gwet calls the generalized Fleiss' kappa ("Scott's pi coefficient").
- The generalized alpha uses r-bar in place of r_i in p'_a and pi_k, and p_a = p'_a (1 - epsilon_n) + epsilon_n with epsilon_n = 1 / (n' r-bar) ("Krippendorff's alpha coefficient").
- The page writes Gwet's AC chance agreement as T_w / (q (q - 1)) times a sum over k and l of pi_k (1 - pi_k), which irrCAC computes as a sum over k alone; the package follows irrCAC ("Gwet's gamma coefficient").
- Linear weights are 1 minus the distance between categories over the largest possible distance, and quadratic weights square both distances ("Weighting scheme").
