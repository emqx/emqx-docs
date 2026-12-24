---
name: write-update-emqx-docs
description: Create, update, translate, or polish Markdown documentation in emqx-docs, including navigation, examples, and release notes when requested. Use for documentation edits or a requested documentation pull request.
---

# Write and Update EMQX Documentation

## Identify the Change

1. Read the repository's `AGENTS.md` and the applicable writing guides. Identify the intended `release-*` base independently of the current checkout. Confirm the target version, edition, locales, and delivery scope.
2. Use the supplied engineering PR, issue, or specification as the starting evidence for user-visible changes. Verify behavior for the target release against implementation, schemas, tests, API definitions, or the Dashboard. A feature on a newer branch does not establish that it exists on the target branch.
3. Check existing concepts, tasks, examples, references, navigation, and locale counterparts. For each affected file, give a brief reason and classify it as **Must update** if the current documentation would be incorrect, incomplete, misleading, or unusable, or **Suggested update** if the change would improve otherwise correct documentation.
4. Confirm material scope choices before editing the affected files. If the user has already authorized edits to specific files, proceed within that scope. If target-release evidence leaves a material question unresolved, explain the evidence gap or conflict, identify the affected content, and ask for the detail needed to resolve it. Defer that part and continue with verified work.

## Choose an Existing or New Page

- Identify the reader's goal, entry point, prerequisites, and expected result. Use these to decide where readers will look and how much detail they need.
- Extend an existing page when the material fits its purpose and reader journey. Create a new page when the subject has a distinct reader goal or needs a dedicated entry point.
- For a new English troubleshooting page, use an applicable template or a representative troubleshooting page from the target branch. If neither is available, adapt the [troubleshooting template](assets/troubleshooting-template.md). Remove template comments, placeholders, and unused sections before publishing.
- Before changing multiple pages or restructuring navigation, present each proposed page's purpose and placement. Confirm material decisions about page boundaries or navigation before editing unless the user already approved them.

## Edit in Context

- Use the smallest coherent change. Read the full page and comparable pages before changing placement or headings. Include the prerequisites, steps, results, and limitations that readers need.
- Preserve exact Dashboard labels, commands, configuration keys, API paths, examples, and verified defaults. Preserve technical meaning between `en_US` and `zh_CN` when both are in scope. For existing pages, leave Japanese translation out of ordinary EN/ZH updates. For new pages, check the target branch's navigation generator and locale requirements, including whether a Japanese placeholder is needed.
- For added, moved, renamed, or deleted pages, inspect `dir.yaml` and `gen.py`. Use a scalar path for a navigation leaf. Edit the navigation or other source of truth and regenerate outputs as the branch requires.
- For tasks that add or replace UI screenshots, or require deciding whether to include one, read the [screenshot guidelines](references/screenshots.md).
- Do not expose real sensitive information in prose, code blocks, commands, logs, examples, payloads, or screenshots. Check for credentials, passwords, tokens, secrets, API keys, private keys, internal hostnames or IP addresses, account, project, or deployment identifiers, personal information, and similar data. Use obvious placeholders or verified mock data while preserving the documented syntax. Do not replace intentionally public endpoints or confirmed non-sensitive example values.
- When a change ships in different patch versions across release series, cite only the first applicable patch for the current series in versioned feature documentation. When syncing to another `release-*` branch, verify the first patch that includes the change in the destination series and update the version and any earlier-version caveat in all affected locales, even if Git merges the text cleanly.
- Keep feature documentation and release notes in separate PRs unless requested otherwise. For release notes, start from the original change description in the `emqx` repository and verify it against the engineering change. Preserve the engineering PR number, version applicability, limitations, and user-visible change. Follow the section structure already used for that release and locale.

## Validate and Deliver

1. Review the changed files, including any untracked additions, for technical accuracy, locale alignment, and scope. Run `git diff --check` and the relevant checks from `CONTRIBUTING-EN.md` or `CONTRIBUTING-CN.md`. Verify new links, anchors, assets, and navigation. The repository's `.github/scripts/directory_check.py` can delete pages. Run it only in a disposable checkout with independent files if the change requires it.
2. When asked to create a documentation PR, branch from the intended release and use the repository's existing contribution workflow. Use `YYMMDD-r<version>-<topic>` for a new branch by default. Use `r63` for general `release-6.3` work and `r631` for changes specific to EMQX 6.3.1. Use the branch creation date in the user's time zone and a short, lowercase, hyphen-separated topic. Keep an explicitly supplied branch name or the current PR head.
3. Commit the scoped changes, push the feature branch, and open the PR against the intended release when authorized. When branching from `origin/release-*`, use `--no-track` or unset any inherited release upstream. On first push, explicitly set the feature branch as the upstream, for example with `git push -u origin <feature-branch>`. Summarize the user-visible change, cite the engineering source when available, and report the checks actually run. Set a release milestone when its mapping is known and the repository requires one.
4. Report changed files, validation results, material uncertainties, and the PR link or current delivery state.
