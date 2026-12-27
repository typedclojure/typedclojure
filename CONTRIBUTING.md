# Contributing
 
Please abide by the [Typed Clojure Contributor Code of Conduct](CODE_OF_CONDUCT.md).

## Pull requests

Pull requests welcome! However, there are a couple of house keeping rules.

### 1. Enforce "Append-only branches" ruleset

All pull requests are squashed when merged, so the commit history doesn't matter.

It's not ok to force-push to branches on forks that send pull requests to this repo.

To prevent this problem, please enforce append-only branches for _all_ branches on your fork, with the following:
1. Go to "Settings" on your fork (`https://github.com/<user>/typedclojure`)
2. "New ruleset” => “New branch ruleset”
3. "Name" => "Append-only branches"
4. “Enforcement status" => "Enabled”
5. “Add target" => "Include all branches”
6. “Restrict deletions" => :ballot_box_with_check:
7. “Block force pushes" => :ballot_box_with_check:
8. Then click “Create”.

Please create a separate fork for day-to-day activities if you need more freedom.
Alternatively, send yourself a PR and advertise it on [Slack](https://clojurians.slack.com/archives/C051QCQUF)
instead of sending PR's to this repo.

### 2. Enable Maintainer access

Every PR must check [Allow edits and access to secrets by maintainers](https://docs.github.com/en/pull-requests/how-tos/work-with-forks/allowing-changes-to-a-pull-request-branch-created-from-a-fork).

Be prepared for maintainers to push to your branch, and make any changes deemed necessary. With that in mind, be prepared
to be a coauthor on the final squashed commit if your pull request is merged.

### 4. Add the "Ambrose BS + Rich Hickey" copyright notice to all new `src` code

This is not necessary for scripts and tests.

We no longer require a Clojure CA.

```
;;   Copyright (c) Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (https://opensource.org/license/epl-1-0/)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.
```

### 5. Your code may not be used

Sometimes, a maintainer will use a PR as inspiration and implement it themselves, closing the original PR.

This may or may not happen with a discussion but the reasons will usually be self evident, hop on [Slack](https://clojurians.slack.com/archives/C051QCQUF) to chat about it
if needed.
