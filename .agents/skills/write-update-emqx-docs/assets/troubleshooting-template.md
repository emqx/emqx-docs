<!--
Use this template for an English troubleshooting topic.

Before publishing:
- Replace every bracketed placeholder with verified content.
- Remove all template comments.
- Remove optional sections that do not help the reader diagnose or resolve the problem.
- Give each scenario a specific, descriptive heading. Do not publish headings such as "Scenario 1."
- Use "Diagnose the Problem" for a section that contains diagnostic steps only. Use "Troubleshooting Steps"
  when the same procedure includes diagnosis, corrective actions, and verification.
- Preserve exact error messages, UI labels, commands, paths, configuration keys, defaults, thresholds, and version boundaries.
- Include an error message or log pattern only when it is verified. Do not invent representative output.
-->

# [Problem, Error, or Alert Name]

<!--
Required. In one or two short paragraphs:
- Define the problem, error, or alert.
- State the affected product, feature, deployment type, edition, or version when relevant.
- Summarize the likely user-visible impact.
-->

[Explain what the problem means, where it occurs, and what it can affect.]

<!-- Optional. Include only when readers must prepare access, tools, IDs, logs, or permissions before troubleshooting. -->

## Prerequisites

- [Required access, permission, tool, identifier, log source, or prerequisite.]

<!--
Optional. Include this section only when the impact requires more detail than the introduction can provide,
such as effects on availability, message delivery, security, billing, or data integrity.
-->

## Impact

- [Describe what happens while the problem persists.]
- [State whether service, existing connections, new connections, messages, data, or billing are affected.]

<!--
Required for scenario-based troubleshooting. Repeat the following scenario block as needed.
Use a heading that identifies the actual condition or cause.
-->

## [Specific Scenario or Condition]

### Symptom

<!--
Describe observable behavior. Include exact errors, states, metrics, or log patterns only when they are verified
and help the reader identify this scenario. Add a fenced text block only when a verified message or pattern is useful.
-->

[Describe how the reader can recognize this scenario.]

### Possible Causes

<!-- List only causes supported by product behavior or diagnostic evidence. -->

- [Possible cause supported by verified evidence.]
- [Another possible cause, if applicable.]

### Resolution

<!-- Give actions specific to this scenario. Use numbered steps when order matters and bullets when it does not. -->

1. [Perform the first corrective action.]
2. [Perform the next corrective action.]

## [Diagnose the Problem or Troubleshooting Steps]

<!--
Required unless each scenario already contains complete diagnostic guidance. Replace this heading with exactly one
of the following:

- "Diagnose the Problem" when the section contains only the steps needed to collect evidence, identify the matching
  scenario, and determine the cause. Keep corrective actions in the relevant Resolution section.
- "Troubleshooting Steps" when the section provides a single end-to-end procedure that includes diagnosis,
  corrective actions, and verification.

Order diagnostic checks from the least disruptive and most informative to the more specific or invasive. If each
scenario requires a different diagnostic procedure, add the steps to the relevant scenario and remove this shared
section only after confirming that the page still provides complete diagnostic guidance.
-->

1. [Open the relevant page, log, metric, API, or command output.]
2. [Collect the identifiers, timestamps, states, or error details needed to classify the problem.]
3. [Compare the evidence with the documented scenarios.]
4. [For Troubleshooting Steps only: Apply the corrective action for the identified cause.]
5. [For Troubleshooting Steps only: Confirm that the expected status, metric, log result, or client behavior is restored.]

## Verify the Resolution

<!--
Required when verification is not already included in each scenario or in Troubleshooting Steps. State objective
evidence that proves the problem is resolved. If verification differs by scenario, add the verification step to each
Resolution section and remove this shared section. If Troubleshooting Steps already includes verification, remove
this section to avoid repeating the same check in two places.
-->

1. [Repeat the operation or check the affected workflow.]
2. [Confirm the expected status, metric, log result, or client behavior.]
3. [Monitor for recurrence over an appropriate period, if needed.]

<!-- Optional. Include only when escalation criteria and required diagnostic information are known. -->

## When to Contact Support

Contact [the appropriate support team] when [specific escalation condition]. Include the following information:

- [Deployment, cluster, node, connector, rule, action, or client identifier.]
- [Relevant timestamps and time zone.]
- [Exact error messages or logs.]
- [Configuration details with credentials and other sensitive values removed.]

<!-- Optional. Link only to pages that directly support diagnosis, resolution, or the reader's next step. -->

## Related Information

- [Descriptive link title](./related-page.md)
