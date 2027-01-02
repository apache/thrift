# How to Contribute #

Thank you for your interest in contributing to the Apache Thrift project!  Information on why and how to contribute is available on the Apache Software Foundation (ASF) web site. In particular, we recommend the following to become acquainted with Apache Contributions:

 * [Contributors Tech Guide](http://www.apache.org/dev/contributors)
 * [Get involved!](http://www.apache.org/foundation/getinvolved.html)
 * [Legal aspects on Submission of Contributions (Patches)](http://www.apache.org/licenses/LICENSE-2.0.html#contributions)

## GitHub pull requests ##

For security reports, follow [SECURITY.md](SECURITY.md) before posting anything publicly.

We prefer GitHub pull requests. Start by searching [Apache Thrift Jira](https://issues.apache.org/jira/browse/THRIFT)
for an existing ticket. Create one for a significant change if none exists.
Trivial fixes such as typos and compiler warnings do not need a ticket.

For a bug, give the expected and actual results, the compiler and library versions,
and the smallest input and command that reproduce it. Include the IDL or the
client, server, transport and protocol when relevant. Say which steps you verified.
For a feature, describe the use case, any workaround and an example of success.

1. Fork [apache/thrift](https://github.com/apache/thrift), clone your fork and create a
   branch. Use the ticket key as the branch name when possible.
2. Include tests for your change. For a bug fix, write a test that reproduces the problem
   before applying the fix. Follow the [coding standards](doc/coding_standards.md)
   and run `make style` for the languages it covers.
3. [Squash your changes](#squash-your-changes) into one commit per issue. Use the same
   summary for the commit subject and the PR title, starting with the Jira key if you have
   one. For code changes, list the affected languages on the next line, separated by commas.

       THRIFT-9999: Fix connection timeout handling
       Client: cpp,java

4. Push your branch and open a PR against `apache:master`. Use the
   [PR template](.github/pull_request_template.md) to describe the problem and the fix.
   Adapt the headings to the change. See [AI generated content](#ai-generated-content)
   for attribution.
5. Check the CI results and respond to review comments. A committer merges the PR.
   If you need a review, you can ask on the [Thrift mailing list](https://thrift.apache.org/mailing).

## If you want to build the project locally ##

- Windows builds with Visual Studio: [CMake README](build/cmake/README.md)
- Native C++ on Windows: [C++ README](lib/cpp/README.md#using-thrift-with-c-on-windows)
- Unix builds with Docker: [Docker README](build/docker/README.md)

## If you want to review open issues... ##

 1. Review the [GitHub Pull Request Backlog](https://github.com/apache/thrift/pulls).  Code reviews are open to all.
 2. Review the [Jira issue tracker](https://issues.apache.org/jira/browse/THRIFT).  You can search for tickets relating to languages you are interested in or currently using with thrift, for example a Jira search (Issues -> Search For Issues) query of ``project = THRIFT AND component in ("Erlang - Library") and status not in (resolved, closed)`` will locate all the open Erlang Library issues.

## If you discovered a defect... ##

Follow the [GitHub pull request steps](#github-pull-requests) to find or file a ticket
and submit a fix. For security reports, follow [SECURITY.md](SECURITY.md).

## Contributing via Patch ##

To create a patch from changes in your local directory:

    git diff > ../THRIFT-NNNN.patch

then wait for contributors or committers to review your changes, and then for a committer to apply your patch.  This is not the preferred way to submit changes and incurs additional overhead for committers who must then create a pull request for you.

## GitHub recipes for Pull Requests ##

Sometimes committers may ask you to take actions in your pull requests.  Here are some recipes that will help you accomplish those requests.  These examples assume you are working on Jira issue THRIFT-9999.  You should also be familiar with the [upstream](https://help.github.com/articles/syncing-a-fork/) repository concept.

### Squash your changes ###

On your feature branch, run `git log` to count your commits, then run
`git rebase -i HEAD~N`, replacing `N` with that count. Leave the first commit as
`pick` and change the others to `fixup`. Check that the resulting commit message
includes the required language and attribution lines.

If the PR is already open, [update the PR branch](#update-the-pr-branch) after you finish rewriting history.

A more detailed walkthrough of a squash can be found at [Git Ready](http://gitready.com/advanced/2009/02/10/squashing-commits-with-rebase.html).

### Rebase your pull request ###

To resolve conflicts with master, rebase your feature branch on the latest upstream commit.

    git checkout THRIFT-9999
    git fetch upstream
    git rebase upstream/master

Resolve any conflicts, run the tests and [update the PR branch](#update-the-pr-branch).

### Fix a bad merge ###

If your branch includes unrelated commits, create a clean branch from `upstream/master`
and cherry-pick only your commits in chronological order.

    git fetch upstream
    git checkout -b THRIFT-9999-take-2 upstream/master
    git cherry-pick <oldest-commit> <next-commit>

[Squash your changes](#squash-your-changes) if needed. Push the replacement branch
to the original PR branch as described below.

### Update the PR branch ###

After rewriting history, check that the current branch contains the changes you want
to publish. To update an existing PR from your fork's `THRIFT-9999` branch, run:

    git push --force-with-lease origin HEAD:THRIFT-9999

If the lease fails, check what changed on the remote branch before trying again.

## AI generated content ##

Follow the [ASF Generative Tooling Guidance](https://www.apache.org/legal/generative-tooling.html).
For AI-assisted changes, we strongly recommend a `Generated-by:` or `Co-Authored-By:`
trailer in the commit. Name the tool and version in the PR description, or say that
no AI was used. Keep session and conversation links out of both.
