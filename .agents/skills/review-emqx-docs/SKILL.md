---
name: review-emqx-docs
description: Review emqx-docs pages, pull requests, diffs, translations, review comments, or proposed wording for technical accuracy, scope, structure, and locale quality.
---

# Review EMQX Documentation

1. Confirm the target release and edition, source material, locales, and review scope. For PRs, check the actual base, head, and changed files. Read the repository's `AGENTS.md`, applicable writing guides, complete affected pages, and representative pages of the same type.
2. Verify technical claims first. Compare the change with evidence for the target release, such as implementation, schemas, tests, or Dashboard labels. Check defaults, prerequisites, conditions, limits, exceptions, failure behavior, syntax, and user-visible results. Record uncertainties that require confirmation. For a language-only request, focus on clarity, terminology, and semantic preservation.
3. Check completeness and scope. Compare the before and after text to identify lost technical facts. Distinguish required changes from optional improvements. Check placement, existing anchors, navigation in `dir.yaml`, and required locale counterparts when relevant.
4. Read each in-scope locale independently for natural phrasing and established terminology. Then compare localized versions for differences in meaning, including actors, conditions, certainty, requirements, exceptions, and version boundaries. Verify technical literals and UI labels.
5. Lead with actionable issues in order of impact. For each, give the location, evidence, reader impact, and proposed wording or next check. Separate findings that need confirmation and optional wording improvements. If there are no findings, say so and identify any material verification gaps.
6. Apply only approved findings when requested. Follow the repository's editing and validation workflow and preserve the original delivery scope.
