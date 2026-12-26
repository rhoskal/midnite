(** Test driver for the jobs fixture. [select] writes a proposed lock to stdout.
    [replay] checks the app using only the mutable project and the exact
    dependency bytes verified against a lock on stdin. The company trust tests
    take [fixtures] as issuer inputs, use [check-scope] on each authenticated
    target and [check-pin] on the company's notice keys. Supply the independent
    approvals with [--test-records] and, for selection only, unavailable scopes
    so failure isn't mistaken for an empty list of releases. This executable
    checks identities and record shapes, not signatures or freshness. *)
