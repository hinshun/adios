# A Result is either `{ ok = true; value; }` or `{ ok = false; diagnostics; }`, where
# diagnostics is a list of diagnostic records (see ./error.nix). Nothing here throws:
# builtins.tryEval cannot recover a thrown value, so anything that wants to compose or
# collect more than one failure has to carry its failures as plain values instead.
#
# bind chains a step onto the one before it: it only runs if its input succeeded, and a
# failure short-circuits, same as an exception would. collect/collectAttrs fold a set of
# independent steps (many options, many modules): every one runs regardless of the
# others, and a failure gathers the diagnostics of every failed step, not just the first.
_:
rec {
  ok = value: {
    ok = true;
    inherit value;
  };

  err = diagnostics: {
    ok = false;
    inherit diagnostics;
  };

  err1 = diagnostic: err [ diagnostic ];

  bind = f: r: if r.ok then f r.value else r;

  collect =
    results:
    let
      failed = builtins.filter (r: !r.ok) results;
    in
    if failed == [ ] then
      ok (map (r: r.value) results)
    else
      err (builtins.concatMap (r: r.diagnostics) failed);

  # Same fold as collect, keyed, for an attrset of Result (options by name, modules by
  # path) where the caller wants the keys back on success.
  collectAttrs =
    results:
    let
      names = builtins.attrNames results;
      failedNames = builtins.filter (n: !results.${n}.ok) names;
    in
    if failedNames == [ ] then
      ok (builtins.mapAttrs (_: r: r.value) results)
    else
      err (builtins.concatMap (n: results.${n}.diagnostics) failedNames);
}
