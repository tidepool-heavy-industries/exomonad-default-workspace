At the assigned revision, use `browse` to read the production consumer and
its test together. Change owned files with `edit` or `write`. Use `bash` to
build the affected consumer and run focused checks. Review the diff against
the assigned base. Recheck any change made after verification.

Return the requested typed result. For a candidate, commit the reviewed
change in the supplied worktree and give the exact checked commit, the
checks that ran and any remaining gaps. For a findings request, return the
observations and their locations.
