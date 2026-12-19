# Introduction to homomorpheR

## The problem this package addresses

A recurring situation in biomedical research: several sites hold patient
records that cannot leave the institutions that collected them, and one
would like to fit a single model to the pooled data.

It is well known that for many models fit to row-partitioned data this
is easy to do. The log-likelihood, the score, and the information matrix
are all *sums over observations*, so they are also sums over sites. An
optimizer fitting such a model never needs an individual record — it
needs the total of the per-site contributions at whatever parameter
value it is currently considering. If the sites can compute that total
without revealing their individual contributions, the fit proceeds
exactly as it would on pooled data.

Homomorphic encryption is what makes the total computable. It is a form
of encryption under which certain arithmetic still works: you can add
two encrypted numbers and get an encryption of their sum, without
decrypting either one. The party doing the adding learns nothing.

`homomorpheR` supplies the coordination layer — the sites, the
aggregator, and the protocol connecting them — on top of the encryption
provided by the `openfhe.R` package.

The point worth keeping in view is that **the statistical machinery does
not change**. The vignettes here fit Cox models with `survival`, maximum
likelihood with [`stats4::mle()`](https://rdrr.io/r/stats4/mle.html),
and penalized regression with `CVXR`, all unmodified. Only the function
that returns the summary at each iteration is different.

## Terms you will meet

Encryption brings its own vocabulary, and a few of those words appear in
the function names and in the vignettes that follow. None of them
require a cryptography background. Where a word has a standard
cryptographic name that you will meet in the `openfhe.R` documentation
or in the literature, it is given in parentheses on first mention and
then set aside in favor of the plainer term.

- **Encrypted value** (*ciphertext*). The result of encrypting a number
  or a vector of numbers. Encrypted values can be added to each other,
  and multiplied, without being decrypted first. Every encrypted
  quantity in these vignettes is one of these.

- **Cleartext value** (*plaintext*). The ordinary, unencrypted number —
  what you started with, and what you get back after decryption. Note
  that in the encryption API this word also names an intermediate
  *encoded* form, produced just before encryption; that is why function
  names such as
  [`make_ckks_packed_plaintext()`](https://openfheorg.github.io/openfhe.R/reference/make_ckks_packed_plaintext.html)
  contain it.

- **Slot.** An encrypted value is not a single number but a vector with
  a fixed number of positions, typically thousands. Each position is a
  slot. One arithmetic operation acts on every slot at once, which is
  what makes encrypted vector arithmetic affordable. You generally use
  the first few slots and ignore the rest.

- **Site.** A party holding data that must not leave its institution. In
  this package a site is an object carrying its local data and a
  function that returns the site’s summary at a given parameter value.
  Sites never share their data, and never see each other’s
  contributions.

- **Aggregator** (*computing party*, *evaluator*). The party that
  collects the encrypted per-site summaries, adds them together while
  they are still encrypted, and obtains the total. It sees only
  encrypted quantities in transit, apart from an `NA` that a site
  returns in the clear when it cannot evaluate its summary at a
  parameter value.

- **Public and secret key.** The standard public-key pair. Encryption
  uses the public key, which everyone may hold; decryption uses the
  secret key. Who holds the secret key is the central design question in
  these protocols, and the answer distinguishes the two kinds of
  aggregator below.

- **Evaluation keys.** Additional keys that *authorize* particular
  operations on encrypted values — multiplying two of them, summing
  across slots, rotating a vector. They are generated alongside the key
  pair and travel with the public key. They permit computation; they do
  not permit decryption.

- **Threshold keys.** A key arrangement in which no single party holds
  the secret key. Each party holds only a share, the public key is built
  jointly from all of them, and decryption requires every party to
  contribute. No proper subset can decrypt anything. This removes the
  residual trust that an ordinary key pair leaves with whoever holds the
  secret key.

- **Precision budget** (*multiplicative depth*, *levels*). Real-valued
  encrypted arithmetic is approximate, and each multiplication consumes
  part of a finite budget of precision fixed when the encryption
  parameters are chosen. Additions are essentially free; multiplications
  are not. When the budget is exhausted, further multiplications return
  values that are simply wrong. The aggregation patterns in these
  vignettes are deliberately shallow — mostly sums — so a small budget
  suffices.

- **Scheme.** The particular encryption construction in use. Two appear
  here. **CKKS** handles real numbers approximately and is what nearly
  every vignette uses, since statistical quantities are real-valued.
  **BFV** handles integers exactly, and is used where the answer is a
  count and no approximation is acceptable. The choice is an
  implementation detail of each vignette, stated in its opening
  paragraph.

That is the whole vocabulary. The vignettes that follow describe the
protocols using only these terms.

## How the pieces fit together

Three objects are the building blocks for the protocol.

A **site** is built with
[`make_worker()`](https://bnaras.github.io/homomorpheR/reference/make_worker.md).
It holds the site’s data and a function `contribution_fn(data, theta)`
returning that site’s summary at the parameter value `theta`. If a
parameter value breaks the computation — an extreme value that the
site’s solver cannot handle — the function returns `NA`, and that signal
propagates back to the optimizer rather than corrupting the fit.

[`make_worker()`](https://bnaras.github.io/homomorpheR/reference/make_worker.md)
builds a `LocalSite` — a site whose records are in this R session. The
master reaches every site through one generic,
`contribute(site, theta)`, and what comes back is **already encrypted**:
the site encrypts under the public key the master broadcast, so no
individual site’s cleartext contribution ever reaches the aggregator.
That is the property the whole protocol rests on, and it is why
`contribution_fn` returns a plain number while
[`contribute()`](https://bnaras.github.io/homomorpheR/reference/contribute.md)
— not you — does the encrypting.

When the records are not in this session, subclass `RemoteSite` and give
it
[`set_public_params()`](https://bnaras.github.io/homomorpheR/reference/set_public_params.md)
and
[`contribute()`](https://bnaras.github.io/homomorpheR/reference/contribute.md)
methods; under threshold keys it also needs
[`keygen_round()`](https://bnaras.github.io/homomorpheR/reference/keygen_round.md)
and
[`partial_decrypt()`](https://bnaras.github.io/homomorpheR/reference/partial_decrypt.md)
(see
[`?RemoteSite`](https://bnaras.github.io/homomorpheR/reference/RemoteSite.md)).
The package deliberately ships no implementation: transports differ too
much, and a cryptography package has no business carrying an HTTP
client. The extension is small:

``` r

HttpSite <- S7::new_class("HttpSite", parent = RemoteSite,
                          properties = list(url = S7::class_character))

S7::method(set_public_params, HttpSite) <- function(site, params) {
    ## Setup: send the public context and key to the far end, which
    ## keeps them. Nothing secret travels.
    send_public_params(site@url, params)
    invisible(site)
}

S7::method(contribute, HttpSite) <- function(site, theta) {
    ## The far side holds the public key and encrypts before replying,
    ## so the wire carries encrypted values -- never a bare number.
    fetch_encrypted_contribution(site@url, theta)
}
```

See
[`?RemoteSite`](https://bnaras.github.io/homomorpheR/reference/RemoteSite.md)
and note in particular how `NA` and runtime errors have to be handled
differently. In our examples, `NA` means *this* `theta` broke the site’s
solver, and because our examples involve optimization, everything works:
the optimizer responds sensibly to a function evaluating to `NA` by
trying a different parameter. A network or timeout failure is not that,
and backing off to another `theta` does nothing about it — signal
[`site_unavailable()`](https://bnaras.github.io/homomorpheR/reference/site_unavailable.md)
instead, which aborts the round.

An **aggregator** is built with either
[`make_ckks_master()`](https://bnaras.github.io/homomorpheR/reference/make_ckks_master.md)
or
[`make_threshold_master()`](https://bnaras.github.io/homomorpheR/reference/make_threshold_master.md).
The two differ in exactly one respect, and it is the respect that
matters:

- [`make_ckks_master()`](https://bnaras.github.io/homomorpheR/reference/make_ckks_master.md)
  creates an aggregator holding an ordinary key pair. It is appropriate
  when one party is permitted to hold the secret key.
- [`make_threshold_master()`](https://bnaras.github.io/homomorpheR/reference/make_threshold_master.md)
  takes the sites and runs threshold key generation through them: each
  site generates its own share and keeps it, so no single party —
  including the aggregator itself — can decrypt alone. The aggregator it
  returns holds only public material, and is already wired to those
  sites.

Because both are the same kind of object underneath, the protocol body
is identical for either. Choosing a trust model means choosing a
constructor, not rewriting the analysis. The one setup difference
follows from the cryptography rather than the API: a joint public key is
built *from* the sites, so under threshold keys the sites are created
first and handed to the constructor, instead of being wired to an
aggregator afterwards with
[`set_workers()`](https://bnaras.github.io/homomorpheR/reference/set_workers.md).

**`master_aggregate(master, theta)`** runs one round. The aggregator
sends `theta` to every site; each site computes its local summary and
encrypts it; the aggregator adds the encrypted summaries together and
decrypts only the total. An optimizer calls this once per iteration, and
the fit proceeds.

The topology is a flat fan-out and fan-in, which is how federated
analysis frameworks such as `distcomp` (Narasimhan, Rubin, et al. 2017;
Narasimhan, Bendersky, et al. 2017) and DataSHIELD (Wolfson et al. 2010;
Gaye et al. 2014) are actually deployed.

### Sites that are not in this R session

Every vignette here runs all parties inside one R session, so that each
is reproducible by running it. That is a simulation of the deployment,
not the deployment itself, and it is worth being explicit about what
changes when the sites are genuinely remote.

The structure does not change. You subclass `RemoteSite` and give it
whatever properties your transport needs — an endpoint, a credential, a
connection object. The object you hold in the aggregator’s session is a
*local handle* for a remote party, not the party itself. Nothing in
[`master_aggregate()`](https://bnaras.github.io/homomorpheR/reference/master_aggregate.md)
needs to know the difference.

Two methods carry the deployment, and they correspond to the only two
moments anything passes between the parties:

- `set_public_params(site, params)` — setup. Send the public context and
  key to the endpoint and have it keep them. Only public material
  travels.
- `contribute(site, theta)` — one round. Send `theta`, and get back a
  value the far end has **already encrypted**.

The ordering in the second one is the whole point: the summary is
encrypted before it leaves the site, so no individual contribution ever
exists in the clear outside the site that produced it.

What the package does not supply is everything else a deployment needs:
transport, authentication, key storage at the endpoint, retry and
timeout policy, and any defense against a party that actively deviates
rather than merely observes.
[`?RemoteSite`](https://bnaras.github.io/homomorpheR/reference/RemoteSite.md)
states the full contract.

## What “the right answer” means

*Precision* is the companion to this page. It sets out what it means for
an encrypted result to be correct: exact for integer counting, and
approximate within a measurable bound for real-valued arithmetic. Read
it before interpreting any number in the vignettes below.

## Which vignette to read

**Queries and aggregation.** Counting across sites without revealing who
contributed what. These are the simplest complete protocols in the
package and the best place to begin: the statistical content is a sum,
so nothing distracts from the mechanics. The Observational Health Data
Sciences and Informatics (OHDSI) network (Hripcsak et al. 2015) would be
a platform for such queries.

- *Privacy-Preserving Count Aggregation* — a single encrypted total,
  with one party holding the secret key.
- *Distributed Query Count with Threshold Keys* — the same count with no
  single party able to decrypt.

**Fitting models across sites.** Fitting a model to data you cannot
pool. Each of these wraps an ordinary R fitting routine that is used
unmodified. The DataSHIELD network (Wolfson et al. 2010; Gaye et al.
2014) and the `distcomp` package (Narasimhan, Rubin, et al. 2017;
Narasimhan, Bendersky, et al. 2017) may be platforms for such model
fitting.

- *Distributed Maximum Likelihood Estimation* — the smallest complete
  model fit, and the place to start in this group.
- *Distributed Stratified Cox Regression* — survival analysis with the
  elastic net penalty across 20 sites, on ovarian cancer gene expression
  data, against `glmnet`.
- *Distributed Cox Regression with Threshold Key Generation* — the same
  fit with no single party able to decrypt.
- *Federated Cross-Validation for the Cox Elastic Net* — choosing the
  penalty weight across the sites.
- *Federated Cox Elastic Net via Consensus ADMM* — convex optimization
  across sites, using `CVXR` unchanged, on the same data.

**Prediction and retrieval.** Two parties, one holding a model and one
holding data, neither willing to reveal theirs.

- *Secure Model Inference on Encrypted Data*
- *Encrypted Logistic Regression Prediction*
- *Federated Cosine Similarity with Site-Private Fine-Tuned Models*

**Adding Gaussian noise.** What changes if each site also adds Gaussian
noise to what it releases. These are demonstrations of the composition
mechanics, not a privacy guarantee or a recommendation.

- *Threshold Cox with Gaussian Noise (Demonstration)*
- *Consensus ADMM with Gaussian Noise (Demonstration)*

For the encryption layer itself — contexts, key generation, encrypted
arithmetic, serialization — see the `openfhe.R` package and its own
vignettes.

## A note on Paillier

Earlier versions of this package implemented the Paillier cryptosystem
natively in R. That code is frozen: it remains exported for the packages
that depend on it, but it is not extended, and the protocols documented
here use the schemes provided through `openfhe.R` instead. The Paillier
vignettes are archived in the `paillier-archive/` directory of the
source repository.

## References

Gaye, Amadou, Yannick Marcon, Julia Isaeva, et al. 2014. “DataSHIELD:
Taking the Analysis to the Data, Not the Data to the Analysis.”
*International Journal of Epidemiology* 43 (6): 1929–44.
<https://doi.org/10.1093/ije/dyu188>.

Hripcsak, George, Jon D. Duke, Nigam H. Shah, et al. 2015.
“Observational Health Data Sciences and Informatics (OHDSI):
Opportunities for Observational Researchers.” *Studies in Health
Technology and Informatics* 216: 574–78.
<https://doi.org/10.3233/978-1-61499-564-7-574>.

Narasimhan, Balasubramanian, Marina Bendersky, and Samuel M. Gross.
2017. *distcomp: Computations over Distributed Data Without
Aggregation*. <https://CRAN.R-project.org/package=distcomp>.

Narasimhan, Balasubramanian, Daniel L. Rubin, Samuel M. Gross, Marina
Bendersky, and Philip W. Lavori. 2017. “Software for Distributed
Computation on Medical Databases: A Demonstration Project.” *Journal of
Statistical Software* 77 (13): 1–22.
<https://doi.org/10.18637/jss.v077.i13>.

Wolfson, Michael, Susan E. Wallace, Nicki Masca, et al. 2010.
“DataSHIELD: Resolving a Conflict in Contemporary Bioscience –
Performing a Pooled Analysis of Individual-Level Data Without Sharing
the Data.” *International Journal of Epidemiology* 39 (5): 1372–82.
<https://doi.org/10.1093/ije/dyq111>.
