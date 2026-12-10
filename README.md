# cascadeLink

This package was developed by me and polished by Claude while I was solving the linkage problem for chapters 1 and 2 of my dissertation.
I had a major problem connecting two datasets that had no common identifiers.
These two datasets had messy names and addresses, and that was it.
I had to come up with a step-by-step methodology, which first required exact matching steps,
where I went down the list of name columns and addresses down to ZIP codes. For the records that did not get matched,
I had to use a fuzzy matching package. However,
problems still arose from fuzzy matching, where one record would get hundreds of match results.
I then turned to a different method, which combines fuzzy matching with columns that identify
whether the two records are a correct match, using a threshold.
This made my matching process more feasible, because it now produced 1:1 records with the highest probability
of matching.

In simple terms, the cascadeLink R package links two datasets that share no common identifier: first, the package runs **a cascade of exact steps**, from the most to the least
specific, and then **fuzzy (Jaro-Winkler) steps** within exact blocks for the records that remain unmatched.
Each step accepts a link only when it is unambiguous, can veto candidate pairs with checks, and can be
scored on records whose true link is known.

## Install

```r
# install.packages("remotes")
remotes::install_github("sy527/cascadelink")
```

## Example

```r
library(cascadelink)

steps <- list(
  # exact: most specific first
  exact_step(c("last", "first", "mid", "addr", "zip")),
  exact_step(c("last", "first", "addr", "zip"), checks = check_middle_initial("mid")),
  exact_step(c("last", "first", "zip"),         checks = check_middle_initial("mid")),
  # fuzzy: similar full name at the same building (address JW >= 0.85, not part of the score)
  fuzzy_step(c("full", "addr"), block = c("zip", "house_no"), threshold = 0.85,
             weights = c(1, 0), min_sim = c(addr = 0.85),
             checks = list(check_first_name("first"), check_middle_initial("mid"))),
  # the only person with this name in the state
  exact_step(c("last", "first", "state"), unique = "one", check_mode = "veto")
)

res <- cascade_link(customers, registry, steps, x_id = "cust_id", y_id = "reg_id", truth = known_links)
res               # per-step summary and answer-key accuracy
res$links         # cust_id, reg_id, step, step_no, score
res$review        # ambiguous records and their candidates
res$unmatched

validate_steps(customers, registry, steps, x_id = "cust_id", y_id = "reg_id", truth = known_links)
attach_links(customers, res)
```

## How a step works

1. **Candidates.** `exact_step(by)` takes pairs whose keys are all equal after `normalize_key()`
   (upper case, no punctuation). `fuzzy_step(compare, block)` takes pairs that agree exactly on `block`
   and scores each `compare` field with `stringdist::stringsim()` (Jaro-Winkler, `p = 0.1`, by default).
   A pair needs every field ≥ `min_sim` and the weighted mean `.score` ≥ `threshold`.
   A blank key or field will never attempt to match.
2. **Checks.** Functions of the candidate pairs (columns `<name>.x`, `<name>.y`, `.score`, `.sim_<field>`)
   that return `TRUE` to keep a pair. Built in: `check_first_name()`, `check_middle_initial()`,
   `check_equal()`, `check_within()` (e.g. id issued no later than a year after the last record),
   `check_gender()` (first name almost always one gender, record the other; table from
   `first_name_gender()`), `check_compatible()` (e.g. credential in the name vs profession on record;
   `credential_type()` finds MD / DDS / NP / PA in a name), `check_in()`; or write your own, e.g.
   `function(d) d$state.x == d$state.y | d$.score > 0.95`.
   `check_mode = "filter"` drops failing pairs before the uniqueness rule; `"veto"` applies the rule to all
   candidates and then rejects a failing winner, so a failing look-alike still makes the record ambiguous.
3. **Uniqueness.** `unique = "one"`: link only if exactly one `y` id is a candidate. `"best"`: the highest
   score (then `order_by`); ambiguous if tied or closer than `min_gap`. `"all"`: every candidate.
   Ambiguous records go to `$review` and on to the next step (`ambiguous = "hold"` stops them).
4. **Cascade.** Linked records leave the pool; the next step sees only the rest. With `one_to_one = TRUE`
   a `y` id is used at most once.

`x` and `y` may hold several rows per id (one per address, one per maiden name, ...): candidates are
counted per id, so a person's own variants never make a record ambiguous.

## Checking accuracy

* `score_links(res, truth)`: per-step accuracy of the links made for records with a known true link.
* `validate_steps(x, y, steps, ..., truth)`: runs each step **on its own** on the records with a known link,
  and, with the true `y` ids removed from `y`, counts the links it still makes (`false_link_pct`): how
  often the rule links a record whose true match is missing from `y`.

## Name helpers

`clean_name()`, `parse_name()` (last / first / middle / suffix from "SMITH, JOHN A MD" or "John A. Smith Jr."),
`canon_first()` and `nickname_table()` (BILL → WILLIAM), `first_name_fits()`, `middle_initial_conflict()`,
`name_credentials()`, `name_suffixes()`, `letters_only()`, `normalize_key()`.

## Large data

Each step's keys are normalized once per column and reused. Fuzzy steps compare every pair inside a
block, so block finely (e.g. ZIP + house number, state + surname initial); a step stops with a message rather
than compare more than `max_pairs` (default 50 million) pairs.
