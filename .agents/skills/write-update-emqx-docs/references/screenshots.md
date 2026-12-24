# UI Screenshots

- Add a screenshot when it helps readers locate an important control, understand a layout, complete a complex step, or recognize a changed interface. Keep essential instructions and results in text so readers can complete the task without the image.
- Verify the target release and match visible UI labels, field order, and state transitions. Keep exact feedback text when readers need it to verify a result or diagnose an issue.
- Follow the target page and nearby pages for asset directory, relative path, image syntax, dimensions, and naming. Use a focused crop, a descriptive English filename without spaces, and alt text that describes what readers need from the image.
- Before adding an image, check for credentials, tokens, private hostnames and IP addresses, account identifiers, and personal data. Follow the redaction steps below for sensitive values. Do not redact intentionally public endpoints or confirmed non-sensitive example values.
- If a required screenshot is unavailable, identify the gap at the intended location in the draft and give the planned image path in the handoff. Verify the screenshot and remove the draft placeholder before publishing.

## Prepare Screenshots for Publication

- Before capture, replace sensitive values with obvious placeholders or verified mock data. Examples include documentation IP addresses (`192.0.2.10`, `198.51.100.10`, `203.0.113.10`), `db.example.com`, `demo_user`, `<YOUR_PASSWORD>`, and `<YOUR_API_TOKEN>`. Avoid realistic key prefixes that could trigger secret scanners or lead readers to mistake examples for usable credentials.
- Keep mock data consistent across related steps, screenshots, and accompanying text. Reuse technical values such as account IDs, resource IDs, IP addresses, CIDR blocks, and hostnames wherever they refer to the same resource. Localize non-sensitive examples such as member notes when the meaning stays the same and each locale is internally consistent.
- Check other screenshots in the same workflow, including unchanged ones, for exposed values and conflicting examples. Report issues outside the agreed editing scope.
- Never capture the same real credentials for separate redaction in each locale. Compare the final images together for details that could reveal a sensitive value when combined.
- Crop out unrelated sensitive areas. If you cannot retake a screenshot, cover the entire sensitive value area, including surrounding whitespace, with a 100% opaque solid rectangle. Leave field labels visible when useful. Never rely on pixelation, blur, or translucent strokes for redaction.
- Prefer a neutral fill that blends with the surrounding UI, such as light gray for light themes or dark blue-gray for dark themes. Avoid distracting colors.
- Export a flattened PNG or WebP and reopen it to inspect the edges of each redacted area. Check account menus for email addresses and avatars, browser URLs for tenant IDs, and local paths for usernames. Look for repeated values in sidebars, dialogs, logs, and terminal prompts.
- Check filenames and alt text. Keep unredacted originals and layered source files out of commits and PR attachments.
- If you suspect a previous exposure, check the affected images in Git history, PR attachments, old public image URLs, and CDN caches where accessible. Report any checks you could not complete. Do not rewrite Git history or purge caches without explicit authorization.
