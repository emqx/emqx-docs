---
name: review-emqx-docs
description: Review emqx-docs pages, pull requests, diffs, translations, review comments, or proposed wording for technical accuracy, scope, structure, and locale quality.
---

# Review EMQX Documentation

1. Confirm the target release and edition, source material, locales, and review scope. For PRs, check the actual base, head, and changed files. Read the repository's `AGENTS.md`, applicable writing guides, complete affected pages, and representative pages of the same type.
2. Verify technical claims first. Start with the sources supplied by the user and check gaps or contradictions against evidence for the target release, such as implementation, schemas, tests, or Dashboard labels. Check defaults, prerequisites, conditions, limits, exceptions, failure behavior, syntax, and user-visible results. If a material gap or conflict remains, identify the affected content and the evidence needed to resolve it. Mark the finding as needing confirmation and continue with independently verified findings. For a language-only request, focus on clarity, terminology, and semantic preservation.
3. Check completeness and scope. Compare the before and after text to identify lost technical facts. Distinguish required changes from optional improvements. Check placement, existing anchors, navigation in `dir.yaml`, and required locale counterparts when relevant.
4. Read each in-scope locale independently for natural phrasing and established terminology. Then compare localized versions for differences in meaning, including actors, conditions, certainty, requirements, exceptions, and version boundaries. Verify technical literals and UI labels. For English or Simplified Chinese proofreading or translation review, use the [language review checks](references/language-review.md).
5. Lead with actionable issues in order of impact. For each, give the location, evidence, reader impact, and proposed wording or next check. Separate findings that need confirmation and optional wording improvements. If there are no findings, say so and identify any material verification gaps.
6. When asked to apply the review, implement approved **Actionable** findings. Apply an **Optional** finding only when the user explicitly selects it. Resolve **Needs confirmation** findings before making the affected edit. Follow the repository's editing and validation workflow and preserve the original delivery scope.

## Check Review Comments and Rewrites

- When evaluating a review comment, independently verify both the reported issue and its cited evidence against the target release. Check whether the suggested wording or example is also correct before recommending it.
- Before finalizing a review, compare removed or rewritten passages against the base. For each removed technical fact, check whether it is preserved elsewhere or superseded by verified behavior. Report any unexplained loss, including missing prerequisites, conditions, limits, exceptions, or observable results.
