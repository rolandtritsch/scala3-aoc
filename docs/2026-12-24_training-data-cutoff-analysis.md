# Training data cutoff analysis: AoC 2024 vs 2025 vs 2026

Date: 2026-12-24
Repository: `scala3-aoc`, projects `2024/`, `2025/`, `2026/` (days 1-12 only, for comparability)
Solver: the `aoc-solver` OpenHands profile (see [oh-aoc-solver-scala][]), model
`deepseek/deepseek-v4.1-flash-1214`

## Motivation

The solver is instructed to never look up solutions online. For an "older" year
like AoC 2025, the puzzles and their solutions could plausibly already be
present in the model's training data, making a correct-looking solution partly
a product of recall rather than reasoning. AoC 2026 is too recent to be in any
training set. This doc compares the two, plus a genuinely old control year
(AoC 2024), to see whether memorization leaves a detectable signature in the
solver's output.

## Scope and method

| Item | Decision |
| --- | --- |
| Years compared | 2024 (days 1-12 only), 2025 (all 12 days — a short year), 2026 (all 12 days — a short year) |
| Signals examined | solution LOC, Scala 3 idiom usage, commit-level fixup/retry rate, memorization red flags, AGENTS.md convention adherence, wall-clock solving time, OpenRouter token/cost usage |
| Attribution source | git history (`scala3-aoc`) and OpenRouter `/activity` API |
| Excluded | `Main.scala`, test files (LOC only; test adherence was still spot-checked), `0000/` template |

## Model and training cutoff

The `aoc-solver` profile's `llm_profile_ref` is `openrouter-deepseek-v4-flash`,
resolving to `deepseek/deepseek-v4.1-flash-1214` — a checkpoint DeepSeek
released 2026-12-14, nine days before the 2026 solving run.

DeepSeek does not publish an official training data cutoff on any model card
for this family. The best public estimate, from third-party temporal-boundary
audits of the preceding `-1017` checkpoint, puts effective training data
collection through roughly mid-2025, with a behavioral cutoff estimate around
July 2025 ([LLM Knowledge Cutoff Dates][]). DeepSeek continuously rolls
checkpoints forward (`-1017` → `-1214`), so the `-1214` checkpoint's actual
cutoff is unknown and could be later.

This matters for the premise: AoC 2025 was published in December 2025 — after
even the conservative July 2025 estimate. If that estimate holds, the puzzle
text for AoC 2025 was not in training data either, and the clean "2025 is
known, 2026 isn't" split this analysis was meant to test may not exist in the
first place. AoC 2024, published and widely discussed well before any
plausible cutoff, is the real control year.

## Token and cost usage (2025 vs 2026 only)

Pulled from OpenRouter's `/activity` endpoint, filtered to
`deepseek/deepseek-v4.1-flash-*`, for the two calendar days each year's run
happened on.

| | 2025 solve (2026-12-22) | 2026 solve (2026-12-23) |
| --- | --- | --- |
| Requests | 5,632 | 3,088 |
| Prompt tokens | 256.5M | 129.0M |
| Completion tokens | 2.65M | 1.24M |
| Reasoning tokens | 1.52M | 0.64M |
| Cached tokens | 244.1M (95%) | 121.5M (94%) |
| Cost | $2.89 | $1.39 |

2026 used roughly half the requests, tokens, and cost of 2025 for the same
scope (12 days x 2 parts) — the opposite of what recall-driven 2025 solving
would predict.

2024's token usage could not be isolated: 2024 and 2025 were solved on the
same calendar day (2026-12-22), and the `/activity` endpoint only reports
daily granularity, so the two years' usage is permanently bucketed together
there regardless of API key validity.

## Code structure

| Metric | 2024 (days 1-12) | 2025 (all 12) | 2026 (all 12) |
| --- | --- | --- | --- |
| Solution LOC | 1,604 | 2,252 | 3,494 |
| Avg LOC/day | 133.7 | 187.7 | 291.2 |
| Non-Main files | 68 | 88 | 110 |
| `enum`/`given`/`extension` files | 8 (11.8%) | 4 (4.5%) | 13 (11.8%) |
| Fixup/retry commits | 0 | 0 | 0 |
| Memorization red flags | none | none | none |
| AGENTS.md convention adherence | correct | correct | correct |
| Wall-clock span | ~9h26m (interleaved with days 13-25) | ~5h00m | ~6h45m |

Caveat on the 2024 span: those 12 days were solved interleaved with the
remaining 13 days of that full 25-day year (claim order is randomized per
`claim_next_part.py`), so 9h26m is not a clean "just these 12 days" figure the
way 2025's and 2026's dedicated runs are.

## Findings

- **LOC grows monotonically across years** (134 -> 188 -> 291 LOC/day,
  2024 -> 2025 -> 2026). This is consistent with either tooling/convention
  drift making solutions more verbose over time, or with older years being
  more compressible via recall — the data cannot distinguish the two.
- **Idiom usage does not track with year age.** 2024 and 2026 have nearly
  identical Scala 3 idiom ratios (11.8% both); 2025 — the year sitting right
  at the edge of the estimated training cutoff — is the low outlier (4.5%).
  If 2025 specifically were the "memorized" year, it should differ from both
  neighbors in a consistent direction, not just on one axis.
- **No fixups, retries, or memorization artifacts in any year.** No commit in
  any of the three years' `src/` history is tagged fix/retry/bug/correct, and
  no hardcoded-looking answers or editorial/external-source references were
  found.
- **2026 was cheaper and produced more code than 2025**, not less — the
  opposite pairing of what a memorized-2025-vs-reasoned-2026 story predicts.

## Verdict

No consistent evidence of training-data memorization was found across any of
the signals examined (tokens, requests, LOC, idiom usage, fixup rate, or
code-level red flags). The most likely explanation for the 2025-vs-2026 token
gap is tooling and workflow maturation between the two runs rather than
recall; the LOC growth trend is better explained by a gradual house-style
drift than by a 2025-specific discontinuity. DeepSeek's unpublished and
continuously-rolling training cutoff also means the original "2025 known,
2026 unknown" premise is weaker than assumed — by the best public estimate,
AoC 2025's puzzle text postdates even the conservative cutoff estimate for
this model family.

## Caveats

- OpenRouter's management key used for this analysis expired mid-task
  (`expires_at` was 2026-12-24T06:43 UTC); a fresh key would be needed to
  extend the token-usage comparison further, though the daily-granularity
  limit would still prevent separating 2024 from 2025.
- "Memorization" was assessed only from artifacts visible in git history and
  the solution code itself (LOC, idioms, commit messages, suspicious
  content). It cannot rule out memorization that produces code
  indistinguishable in structure from first-principles reasoning.
- Quality was assessed via structural proxies (LOC, idiom usage, convention
  adherence), not a full code review.

[oh-aoc-solver-scala]: https://github.com/rolandtritsch/oh-aoc-solver-scala
[LLM Knowledge Cutoff Dates]: https://otterly.ai/blog/knowledge-cutoff/
