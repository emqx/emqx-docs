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

## Check Sensitive Data

- Check prose, code blocks, commands, logs, examples, payloads, and screenshots for exposed credentials, passwords, tokens, secrets, API keys, private keys, internal hostnames or IP addresses, account, project, or deployment identifiers, personal information, and other sensitive data. Flag real sensitive values and recommend replacing them with obvious placeholders or verified mock data without changing the documented syntax. Do not flag intentionally public endpoints or confirmed non-sensitive example values as exposure.

## Check Review Comments and Rewrites

- When evaluating a review comment, independently verify both the reported issue and its cited evidence against the target release. Check whether the suggested wording or example is also correct before recommending it.
- Before finalizing a review, compare removed or rewritten passages against the base. For each removed technical fact, check whether it is preserved elsewhere or superseded by verified behavior. Report any unexplained loss, including missing prerequisites, conditions, limits, exceptions, or observable results.

## Review Screenshot Redaction

- Check that screenshots use obvious placeholders or verified mock values for sensitive fields. Examples include documentation IP addresses (`192.0.2.10`, `198.51.100.10`, `203.0.113.10`), `db.example.com`, `demo_user`, `<YOUR_PASSWORD>`, and `<YOUR_API_TOKEN>`. Recommend replacing realistic key prefixes to avoid scanner false positives and accidental reuse. A prefix alone does not prove exposure.
- Trace mock data through the procedure, including the accompanying text and unchanged screenshots. Flag exposed values and inconsistent account IDs, resource IDs, IP addresses, CIDR blocks, or hostnames for the same resource. Report related issues outside the change separately.
- Compare in-scope localized screenshots side by side for conflicting technical values and details that reveal sensitive information only when combined. Allow localized non-sensitive examples such as member notes when they preserve the meaning and match the text in each locale. If the same real credentials were masked separately across locales, recommend recapturing all affected variants with the same mock data.
- Check that each mask covers the entire sensitive value and surrounding whitespace without revealing the value’s length. Verify that the exported image is flattened and contains no editable layers or recoverable copies of the original content. If you cannot verify this, report **Needs confirmation** and explain what remains unchecked.
- Inspect each image for exposed edges. Check account menus for email addresses and avatars, browser URLs for tenant IDs, and local paths for usernames. Look for repeated values in sidebars, dialogs, logs, and terminal prompts. Check filenames, alt text, and any original or layered files included in the change.
- Flag pixelation, blur, or translucent strokes used to hide sensitive data even when the text is unreadable. Recommend recapturing with mock data, cropping out the area, or covering the full value area with a 100% opaque solid rectangle and exporting a flattened PNG or WebP.
- Classify suggestions about how well the fill color matches the UI as **Optional**. Color choice alone is never a security issue or a reason to block publication.
- If you cannot inspect the image or establish whether the concealed data is sensitive, report **Needs confirmation** and specify what to verify. Avoid reproducing sensitive values in findings. If a real credential has already been shared, recommend revoking or rotating it immediately, then removing exposed copies.
- If you suspect a previous exposure, check the affected images in Git history, PR attachments, old public image URLs, and CDN caches where accessible. Report any checks you could not complete. Keep the review read-only. Rewriting Git history or purging caches requires separate explicit authorization.
