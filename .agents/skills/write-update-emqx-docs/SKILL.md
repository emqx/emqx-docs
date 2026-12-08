---
name: write-update-emqx-docs
description: Create, update, translate, or polish Markdown documentation in emqx-docs, including navigation, examples, and release notes when requested. Use for documentation edits or a requested documentation pull request.
---

# Write and Update EMQX Documentation

## Identify the Change

1. Read the repository's `AGENTS.md` and the applicable writing guides. Identify the intended `release-*` base independently of the current checkout. Confirm the target version, edition, locales, and delivery scope.
2. Use the supplied engineering PR, issue, or specification to identify the user-visible changes. Verify behavior for the target release against implementation, schemas, tests, API definitions, or the Dashboard. A feature on a newer branch does not establish that it exists on the target branch.
3. Check existing concepts, tasks, examples, references, navigation, and locale counterparts. Distinguish pages that must change for correctness or completeness from optional improvements. If an unresolved behavior or scope decision would materially change the result, ask for the missing detail and continue with independent work where possible.

## Edit in Context

- Use the smallest coherent change. Read the full page and comparable pages before changing placement or headings. Include the prerequisites, steps, results, and limitations that readers need.
- Preserve exact Dashboard labels, commands, configuration keys, API paths, examples, and verified defaults. Preserve technical meaning between `en_US` and `zh_CN` when both are in scope. For existing pages, leave Japanese translation out of ordinary EN/ZH updates. For new pages, check the target branch's navigation generator and locale requirements, including whether a Japanese placeholder is needed.
- For added, moved, renamed, or deleted pages, inspect `dir.yaml` and `gen.py`. Use a scalar path for a navigation leaf. Edit the navigation or other source of truth and regenerate outputs as the branch requires.
- Use verified UI screenshots when they help readers complete a step. Remove credentials, private endpoints, and personal data from examples and images.
- Keep feature documentation and release notes in separate PRs unless requested otherwise. For release notes, verify the entry against the engineering change and follow the section structure already used for that release and locale.

## Validate and Deliver

1. Review the changed files, including any untracked additions, for technical accuracy, locale alignment, and scope. Run `git diff --check` and the relevant checks from `CONTRIBUTING-EN.md` or `CONTRIBUTING-CN.md`. Verify new links, anchors, assets, and navigation. The repository's `.github/scripts/directory_check.py` can delete pages. Run it only in a disposable checkout with independent files if the change requires it.
2. When asked to create a documentation PR, branch from the intended release and use the repository's existing contribution workflow. Use `YYMMDD-r<version>-<topic>` for a new branch by default, such as `261208-r63-update-listener-docs`. Keep an explicitly supplied branch name or the current PR head.
3. Commit the scoped changes, push the feature branch, and open the PR against the intended release when authorized. Summarize the user-visible change, cite the engineering source when available, and report the checks actually run. Set a release milestone when its mapping is known and the repository requires one.
4. Report changed files, validation results, material uncertainties, and the PR link or current delivery state.
