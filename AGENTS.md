# EMQX Documentation Instructions

## Choose the Skill

- Use [`write-update-emqx-docs`](.agents/skills/write-update-emqx-docs/SKILL.md) to create, update, translate, or polish documentation.
- Use [`review-emqx-docs`](.agents/skills/review-emqx-docs/SKILL.md) to review pages, translations, diffs, pull requests, or proposed wording. Apply findings only when requested.
- Read the [English writing guide](DOCS-WRITING-GUIDE-EN.md) or [Chinese writing guide](DOCS-WRITING-GUIDE-CN.md) on the target branch for the languages in scope.

## Work on the Target Release

- Confirm the target branch, EMQX version and edition, locales, and requested outcome. Check the working tree before editing and preserve existing changes.
- Verify technical claims against evidence for the target release. Preserve prerequisites, conditions, limits, defaults, version boundaries, exact syntax, and observable behavior.
- Write for technical readers by default. Use plain language for beginners and include deeper technical details when experienced readers need them to make a decision or complete a task.
- Read the full target page and representative pages of the same type. Preserve the document structure unless the task calls for a change. Follow the target locale's terminology and heading conventions.
- Keep changes within scope. Authorization to edit does not by itself authorize a commit, push, PR, review reply, or thread resolution.

## Public Disclosure

- Before pushing changes to this public repository or posting to a public PR, check the diff, examples, screenshots, PR description, and comments for credentials, personal or customer data, internal links, private logs, and details of undisclosed vulnerabilities.
- Use public sources or approved, sanitized summaries in public content.
