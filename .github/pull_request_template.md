<!--
What goes wrong today, and what does this change? Start with a short example
if it helps. A few sentences can cover a small fix. For a larger change, use
headings that fit the work. You can rename or combine the sections below.

Name the affected languages (the Client: line from the commit works).
For a security-sensitive change, follow SECURITY.md and AGENTS.md section 6.
-->

Jira: THRIFT-

<!--
Complete the ticket key, or write "none" and explain why no ticket is needed.
Significant changes need a ticket. Request an account at
https://selfserve.apache.org/jira-account.html if needed.
-->

### Testing

<!--
What did you run and what passed? For a bug fix, name the test that catches
the failure and give the result before and after the fix. For cross tests,
name the client, server and protocol. Say what you could not run or why no
test applies. For a new test, name the CI job and where to find it in the log.

For a generator change, explain each difference in the generated output for
test/ThriftTest.thrift. See AGENTS.md section 7 for language exceptions.
-->

### Compatibility

<!--
What changes for users? Consider the API, generated code, wire format,
defaults, dependencies and packaging. If nothing changes, "None" is enough.

For a protocol or generator change, can older clients talk to newer servers
and vice versa? Mention any limits on rolling back. For a breaking change,
show how to migrate and add the Breaking-Change label in Jira.
For a new feature or changed behaviour, link to the relevant documentation.
-->

### AI assistance

<!--
Name the tool and version, or write "None". For AI-assisted commits, use
a Co-Authored-By or Generated-by trailer (AGENTS.md section 4).
Keep session and conversation links out of the PR and commits. CI checks
Claude Code session links, ChatGPT conversation links and session trailers.
Check other share links yourself. Prose-only changes skip that check too.
-->

### Before submitting

[Contribution guide](https://github.com/apache/thrift/blob/master/CONTRIBUTING.md)

- [ ] The PR title and commit subject start with the Jira key, if applicable.
- [ ] The change is in one commit with a `Client:` line for code changes.
- [ ] I reported test results or explained why no tests apply.
- [ ] For breaking changes, I included migration steps and labelled the Jira ticket.

<!--
For prose-only edits to existing documentation, end the PR title and commit
subject with the CI-skip marker in AGENTS.md section 7. Keep the marker out
of the description because it can end up in the squash commit message.
-->
