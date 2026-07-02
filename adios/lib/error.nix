# Diagnostic construction, and the one place a Result (./result.nix) is allowed to
# become a throw. A diagnostic is `{ severity; code; message; labels; notes; help }`;
# labels point at a source position, captured with builtins.unsafeGetAttrPos right
# where a value is read off its attrset, since a position does not survive being
# passed through a function.
#
# unsafeGetAttrPos returns the position of the start of the whole binding statement
# (`<path> = <value>;`), never of one segment: Nix desugars dotted paths at parse
# time and every level of the desugared tree shares one position, where the first
# segment begins. A label built straight from such a position therefore points at
# the statement's start, not at whatever specific thing is actually wrong. `refine`
# lets a label ask the renderer to narrow the span by reading the source text (which
# it already does to draw the snippet): "value" for the value after the `=` (a type
# mismatch), "key" for one segment of a dotted path (an unknown name). Both degrade
# to the statement's own start if the renderer cannot find a narrower span, so a
# label is never wrong, only sometimes less precise than it could be.
#
# Checks that can be collected return a Result; whatever ends up inside a derivation
# has to be a concrete value in the end, and unwrap/unwrapAttrs are that last
# collapse. Checks that throw directly go through throw/throwMany here, so every
# failure carries the same shape, collected or not.
_:
rec {
  # pos is whatever builtins.unsafeGetAttrPos returned, or null if the value's
  # position is not known. A null pos yields no label rather than a broken one, so a
  # diagnostic degrades to message-only instead of failing to build. Returns a list
  # so callers can concatenate labels from more than one position with ++, where a
  # null one contributes nothing.
  mkLabel =
    style: pos: message: extra:
    if pos == null then
      [ ]
    else
      [
        (
          {
            inherit style message;
            inherit (pos) file line column;
          }
          // extra
        )
      ];

  primary = pos: message: mkLabel "primary" pos message { };

  secondary = pos: message: mkLabel "secondary" pos message { };

  # Like primary, but tells the renderer to point at the value of the assignment pos
  # anchors (between its `=` and the closing `;`), not the assignment's own start.
  primaryValue = pos: message: mkLabel "primary" pos message { refine.kind = "value"; };

  # Like primary, but tells the renderer to point at one specific segment (text) of
  # the dotted attribute path the assignment pos anchors, not the path's own start.
  primaryKey =
    pos: message: text:
    mkLabel "primary" pos message {
      refine = {
        kind = "key";
        inherit text;
      };
    };

  diagnostic =
    {
      code,
      message,
      severity ? "error",
      labels ? [ ],
      notes ? [ ],
      help ? null,
    }:
    {
      inherit
        severity
        code
        message
        notes
        labels
        ;
    }
    // (if help == null then { } else { inherit help; });

  # Throw a batch of diagnostics as one JSON envelope. Nix hands the message through
  # untouched under --log-format internal-json, so a caller on the other side of the
  # process boundary can parse it back into the same list.
  throwMany =
    diagnostics:
    builtins.throw (
      builtins.toJSON {
        version = 1;
        inherit diagnostics;
      }
    );

  # The common case: build one diagnostic and throw it.
  throw = args: throwMany [ (diagnostic args) ];

  # Collapse a Result to its value, throwing the envelope if it failed. Used only at
  # the edge where a Result must become a concrete value, not in a check path, which
  # reads .diagnostics off the Result directly.
  unwrap = r: if r.ok then r.value else throwMany r.diagnostics;

  unwrapAttrs = results: builtins.mapAttrs (_: unwrap) results;
}
