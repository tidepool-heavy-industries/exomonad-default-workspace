For a small fix, start at the assigned source revision. Open the production
consumer and the test that exercises it. Make the change inside the owned
paths, build the affected consumer and run the focused checks. Review the
diff against the assigned base. Recheck any change made after verification.

Return the requested typed result. For a candidate, commit the reviewed
change in the supplied worktree and give the exact checked commit, the
checks that ran and any remaining gaps. For a findings request, return the
observations and their locations.
