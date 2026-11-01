# Plan: pooled-baseline Cox regression and Kaplan–Meier across sites

2026-10-31. Status: design, not started. No code until this plan is agreed.

## Motivation

Veeraragavan, Boudko and Nygård (npj Digital Medicine 9:775, 2026;
monorepo `papers/kaplan_meir_supp.pdf` is the main text,
`papers/kaplan_meir.pdf` the supplementary proofs) fit a federated
Kaplan–Meier curve with threshold CKKS. Full critique in the
monorepo at `notes/paper-critiques/veeraragavan-2026-federated-km.md`.
Theorem numbers below are main-text; the supplement's are in
brackets. Two points from reading it:

1. Their Phase A sends each site's set of unique observed times
   (events and censorings) to the coordinator in plaintext and
   broadcasts the union back to every site. The coordinator sees
   every site's time set separately; with K = 2 each site recovers
   the other's times by set difference. Their Phase A theorem
   (Thm 20) simulates the key-generation transcript *given* the
   grid, so the grid itself is never analyzed.
2. Their Prop. 9 [supp. Prop. 10] says the released curve reveals hazards
   d_i/n_i but not counts. With continuous times d_i = 1 almost
   everywhere, so n_i = 1/h_i; ties need a small integer search
   constrained by n_{i+1} = n_i - d_i - c_i. The released curve
   therefore gives back the aggregate table at event times, and
   with K = 2 the subtraction attack they describe for the
   plaintext protocol still applies to their output.

Counts are integers, so threshold BFV gives the pooled curve
exactly; their CKKS perturbation bounds (Thm 6, Props 10–12; supp. Thm 7, Props 11–13) are
not needed for KM.

All existing homomorpheR Cox vignettes (`cox`, `cox-threshold`,
`cox-threshold-dp`, `cvxr-cox-lasso-dlbcl`) stratify by site, so
risk sets never cross sites and no time ordering is shared. A
pooled baseline needs a shared time axis. Kaplan–Meier is the
β = 0 case of the same computation: the Kalbfleisch–Prentice
baseline survival at β = 0 is the KM estimator, and the Breslow
cumulative hazard at β = 0 is the Nelson–Aalen estimator. One
vignette covers both.

## Threat model

- Sites are autonomous (see the sites-are-remote rule): the
  master never queries site data beyond the agreed exchanges.
- Semi-honest master and sites; static corruption. The master
  does not collude with sites. Malicious behavior is out of scope,
  stated as such in the vignette.
- Threshold decryption: shares live at sites; the master can
  decrypt nothing alone.
- Only agreed outputs are decrypted. Every decrypted quantity is
  listed in the vignette with its size.
- Release to sites implies release to every site, including the
  K = 2 subtraction. The vignette states this for each output.

## Shared time axis

A public grid agreed before any data are touched:
0 = g_0 < g_1 < ... < g_L, chosen from the study design
(follow-up horizon, reporting unit), not from the data. Each
observed time is assigned to its bin. No Phase A, no set union.

- Leakage is controlled by bin width: a statistical choice
  (grouped-time KM / Cox), not a cryptographic one.
- Ground truth for every fit is the centralized fit on the
  binned times: `survfit()` and `coxph(..., ties = "breslow")`
  on `time_binned`. Not the fit on raw times.
- DLBCL time is in years (median follow-up in `cox.Rmd`). Candidate
  grid: monthly to the last follow-up, roughly L ≈ 250. Fits in
  one ciphertext at default ring sizes.
- A minimum risk-set size n_min ends the grid: bins after the
  first g_l with pooled n(g_l) < n_min are merged into one. This
  also bounds the range for the CKKS inverse in Part 2.
  (Determining that cutoff itself releases one number; record it.)

## Part 1: Kaplan–Meier (threshold BFV, exact)

Per site k, on the grid: d_k(l) events in bin l and n_k(l) at
risk at the start of bin l. Encrypt both vectors (one packed
ciphertext each, or interleaved), master adds, sites jointly
decrypt d(l), n(l). KM: S(g_l) = prod_{m <= l} (1 - d(m)/n(m)).
Greenwood variance from the same table.

Decrypted: the pooled (d, n) table on the grid, 2L integers.
This equals what the curve reveals (argument above), so nothing
more is lost by decrypting the table than by releasing the curve.

Check: identical (to integer precision) to `survfit()` on binned
times. Plot pooled KM and per-site KM.

## Part 2: unpenalized Cox with a common baseline

Notation follows coxdev (https://jonathan-taylor.github.io/coxdev/,
notes-no-ties / notes-ties / notes-hessian), unit weights, Breslow
(δ = 0) first. Per site k and bin l, at β:

- S0_k(l) = sum over the risk set of exp(η_j)
- S1_k(l) = sum over the risk set of x_j exp(η_j) (p-vector)
- d_k(l), and site-local sum over events of η_j

All are additive across sites. coxdev's reversed cumulative sums
over sorted times become reversed cumulative sums over bins, done
locally before encryption. Log partial likelihood:

  ℓ(β) = sum_k sum_{events j in k} η_j - sum_l d(l) log S0(l)

Gradient, martingale-residual form:

  ∇ℓ = sum_k sum_{j in k} x_j (δ_j - exp(η_j) Λ(t_j)),
  Λ(g_l) = sum_{m <= l} d(m) / S0(m)    (Breslow cumulative hazard)

### What to decrypt: the design choice

(a) Decrypt S0(l), d(l) per iteration, broadcast Λ, sites compute
    their gradient terms locally, aggregate those encrypted.
    Rejected. S0(l; β) - S0(l+1; β) is the sum of exp(x_j β) over
    subjects leaving in bin l. Across optimizer iterations this is
    evaluated at many β. A bin with one leaver gives exp(x_j β) at
    p + 1 values of β, which determines x_j. Small bins give the
    Laplace transform of the bin's covariate multiset.

(b) Keep the per-bin quantities encrypted. In CKKS, compute
    1/S0(l) and log S0(l) by Chebyshev approximation on a bounded
    range, form d(l)/S0(l), d(l) log S0(l), and S1(l)/S0(l), sum
    over bins by rotation, and decrypt only ℓ(β) (scalar) and
    ∇ℓ(β) (p-vector). Decrypted per iteration: p + 1 numbers, the
    same as the stratified `cox-threshold` vignette. Chosen.

Points to settle for (b):

- Range. Sites standardize X with public scaling or agree a bound
  |x_j| <= B_x; with a bound on |β| (optimizer box, or the
  log-likelihood curvature), S0(l)/N lies in
  [ (n_min/N) e^{-B}, e^{B} ]. N is released anyway. Check that
  Chebyshev degree for that range fits the depth budget without
  bootstrapping; if not, CKKS bootstrapping is available in
  openfhe.R (Advanced vignette).
- openfhe.R surface. Confirm that `EvalChebyshevFunction` /
  `EvalDivide` / `EvalSum` (or rotations) are bound in openfhe.R
  and threshold-CKKS compatible. Not verified while writing this
  note.
- d(l) stays encrypted in (b); the d(l) log S0(l) product is
  ciphertext × ciphertext, one extra level.
- Hessian. sum_l d(l) S1(l) S1(l)^T / S0(l)^2 needs p(p+1)/2
  extra products per bin. Start with BFGS on (ℓ, ∇ℓ), which
  `optim()` takes unchanged; add the observed information at the
  MLE only, for standard errors (p(p+1)/2 numbers, decrypted once).
- Efron. The tied-event sums D(l) = sum over events in bin l of
  exp(η_j) are additive, but the Efron loop runs r = 0..d(l)-1 and
  d(l) is encrypted in (b). Breslow only in the first version.
- Baseline at the MLE: decrypt Λ(g_l; β̂) once, for survival
  predictions. At β = 0 this reproduces Part 1 (Nelson–Aalen /
  KM), which is the check that Part 1 and Part 2 agree.

Check: β̂, ℓ(β̂), standard errors against
`coxph(Surv(time_binned, status) ~ ..., ties = "breslow")` on the
pooled DLBCL data with the same five predictors as `cox.Rmd`.
Report CKKS error. Contrast with the stratified fit from `cox.Rmd`
(same data, site-specific baselines).

## Part 3: penalized (lasso) Cox with a common baseline

coxdev objective with glmnet scaling: f(β) = D(β)/(2n) =
-ℓ(β)/n + const. FISTA with backtracking needs only f and ∇f,
which Part 2 provides with the same p + 1 decrypted numbers per
evaluation. Check against glmnet (`family = "cox"`, Breslow) on
binned times; KKT conditions as in coxdev's penalized-fits page.
Pairs with `cvxr-cox-lasso-dlbcl` (stratified). Later, separate
vignette.

## Vignette

`vignettes/cox-pooled.Rmd` (title to settle), Parts 1 and 2.
Follows the existing pattern: problem, math, protocol, actors,
run, comparison with the centralized binned fit. DLBCL, subgroups
as sites. Heavy CKKS runs precomputed via `data-raw/` and
`RECOMPUTE`, as in `cox.Rmd`; vignette values only from inline R.

Order of work:

1. Part 1 in the vignette (BFV, small, exact). Review.
2. Plaintext prototype of Part 2's per-bin algebra in R against
   `coxph()` on binned times, no encryption. Confirms the
   decomposition and Breslow handling.
3. Chebyshev range/degree study for 1/x and log x on the DLBCL
   range; depth budget.
4. Part 2 encrypted. Review.
5. Part 3, separate vignette.

## Open questions for the user

- Grid unit for DLBCL (monthly?) and n_min.
- Whether the observed information is decrypted at the MLE.
- Python twin in homomorphepy: same plan, after the R vignette.
