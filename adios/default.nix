let
  types = import ./types.nix {
    korora = import ../types/types.nix;
  };

  # Error-as-value combinators (result) and diagnostic construction (error), used
  # throughout this file so a failed check can be collected instead of thrown.
  result = import ./lib/result.nix { };
  error = import ./lib/error.nix { };

  # Helper functions for users, accessed through `adios.lib`
  lib = {
    importModules = import ./lib/importModules.nix { inherit adios error; };
    inherit result error;
  };

  inherit (builtins)
    any
    attrNames
    listToAttrs
    mapAttrs
    concatMap
    isAttrs
    genericClosure
    filter
    isString
    split
    head
    tail
    foldl'
    attrValues
    substring
    concatStringsSep
    intersectAttrs
    functionArgs
    ;

  optionalAttrs = cond: attrs: if cond then attrs else { };

  # A coarse grained options type for input validation
  optionsType = types.attrsOf types.attrs;

  # Default in error messages when no name is provided
  anonymousModuleName = "<anonymous>";

  # Call a function with only it's supported attributes.
  callFunction = fn: attrs: fn (intersectAttrs (functionArgs fn) attrs);

  # Compute options from defaults & provided args. Returns an attrset of Result (see
  # ./lib/result.nix), not of plain values: a caller that wants the values back
  # unwraps lazily with error.unwrapAttrs, so a bad option's Result only throws if
  # something actually reads that key, while a checker can fold every entry with
  # result.collectAttrs to report every bad option in one pass instead of stopping
  # at the first.
  computeOptions =
    let
      # pos is the position of the binding that set value (its default, its
      # defaultFunc, or the value the caller passed). primaryValue points the label
      # at the value itself, not at the start of the binding pos anchors.
      checkOption =
        pos: errorPrefix: option: value:
        let
          err = option.type.verify value;
        in
        if err == null then
          result.ok value
        else
          result.err1 (
            error.diagnostic {
              code = "adios.option.type-mismatch";
              message = "${errorPrefix}: ${err}";
              labels = error.primaryValue pos "wrong type here";
            }
          );
    in
    {
      # Computed args fixpoint
      args,
      # Error prefix string
      errorPrefix,
      # Defined options
      options,
      # Passed options
      passedArgs,
    }:
    listToAttrs (
      concatMap (
        name:
        let
          option = options.${name};
          errorPrefix' = "${errorPrefix}: in option '${name}'";
        in
        # Nested options: recurse, merging passed values with the declared defaults.
        # Checked first: a sub option has no type of its own, so a value passed at
        # its name must recurse rather than hit the scalar type check. The recursive
        # call returns an attrset of Result too; collectAttrs folds it to one Result
        # of plain values, so a sub option reads exactly like a leaf option.
        if option ? options then
          let
            value = result.collectAttrs (computeOptions {
              inherit args;
              errorPrefix = errorPrefix';
              inherit (option) options;
              passedArgs = passedArgs.${name} or { };
            });
          in
          if value.ok && value.value == { } then [ ] else [ { inherit name value; } ]
        # Explicitly passed value
        else if passedArgs ? ${name} then
          [
            {
              inherit name;
              value =
                checkOption (builtins.unsafeGetAttrPos name passedArgs) errorPrefix' option
                  passedArgs.${name};
            }
          ]
        # Default value
        else if option ? default then
          [
            {
              inherit name;
              value = checkOption (builtins.unsafeGetAttrPos "default" option) errorPrefix' option option.default;
            }
          ]
        # Computed default value
        else if option ? defaultFunc then
          [
            {
              # Compute value with args fixpoint
              inherit name;
              value = checkOption (builtins.unsafeGetAttrPos "defaultFunc" option) errorPrefix' option (
                callFunction option.defaultFunc args
              );
            }
          ]
        # Nothing passed & no default. Leave unset.
        else
          [ ]
      ) (attrNames options)
    );

  # Lazy typecheck options. pos is the position of the module's whole options field:
  # a bad option definition is a module author mistake, so the label points at the
  # declaration and no further.
  checkOptionsType =
    pos: errorPrefix: options:
    mapAttrs (
      name: option:
      if option ? options then
        { options = checkOptionsType pos "${errorPrefix}: in option '${name}'" option.options; }
      else
        let
          err = types.modules.option.verify option;
        in
        if err != null then
          error.throw {
            code = "adios.option.invalid-definition";
            message = "${errorPrefix}: in option '${name}': type error: ${err}";
            labels = error.primary pos "declared here";
          }
        else
          option
    ) options;

  # Lazy type check an attrset. pos labels the declaring field as a whole.
  checkAttrsOf =
    pos: errorPrefix: type: value:
    let
      err = type.verify value;
    in
    if err == null then
      value
    else if isAttrs value then
      mapAttrs (name: checkAttrsOf pos "${errorPrefix}: in attr '${name}'" type) value
    else
      error.throw {
        code = "adios.module.invalid-definition";
        message = "${errorPrefix}: in attr: ${err}";
        labels = error.primary pos "declared here";
      };

  # Check a single type with error prefix. pos labels the declaring field as a whole.
  checkType =
    pos: errorPrefix: type: value:
    let
      err = type.verify value;
    in
    if err == null then
      value
    else
      error.throw {
        code = "adios.module.invalid-definition";
        message = "${errorPrefix}: ${err}";
        labels = error.primary pos "declared here";
      };

  # Type check a module lazily
  loadModule =
    def:
    let
      namePos = builtins.unsafeGetAttrPos "name" def;
      errorPrefix =
        if def ? name then
          "in module ${checkType namePos "in module: while checking 'name'" types.string def.name}"
        else
          "in module";
    in
    # The loaded module instance
    {
      options =
        checkOptionsType (builtins.unsafeGetAttrPos "options" def) "${errorPrefix} options definition"
          (def.options or { });

      modules = mapAttrs (_: loadModule) (def.modules or { });

      lib =
        checkType (builtins.unsafeGetAttrPos "lib" def) "${errorPrefix}: while checking 'lib'"
          types.modules.lib
          (def.lib or { });

      types =
        checkAttrsOf (builtins.unsafeGetAttrPos "types" def) "${errorPrefix}: while checking 'types'"
          types.modules.typedef
          (def.types or { });

      inputs =
        checkAttrsOf (builtins.unsafeGetAttrPos "inputs" def) "${errorPrefix}: while checking 'inputs'"
          types.modules.input
          (def.inputs or { });
    }
    // (optionalAttrs (def ? name) {
      name = checkType namePos "${errorPrefix}: while checking 'name'" types.string def.name;
    })
    // (optionalAttrs (def ? impl) {
      impl =
        checkType (builtins.unsafeGetAttrPos "impl" def) "${errorPrefix}: while checking 'impl'"
          types.function
          def.impl;
    });

  # Merge lhs & rhs recursing into suboptions
  mergeOptionsUnchecked =
    options: lhs: rhs:
    lhs
    // rhs
    // listToAttrs (
      concatMap (
        optionName:
        let
          option = options.${optionName};
        in
        if option ? options then
          [
            {
              name = optionName;
              value = mergeOptionsUnchecked option.options (lhs.${optionName} or { }) (rhs.${optionName} or { });
            }
          ]
        else
          [ ]
      ) (attrNames options)
    );

  # Split string by separator
  splitString = sep: s: filter isString (split sep s);

  # Return absolute module path relative to pwd
  absModulePath =
    pwd: path: toString (if substring 0 1 path == "/" then /. + path else /. + pwd + "/${path}");

  # Get a module by it's / delimited path
  getModule =
    module: name:
    assert name != "";
    if name == "/" then
      module
    else
      let
        tokens = splitString "/" name;
      in
      # Assert that module input begins with a /
      if head tokens != "" then
        error.throw {
          code = "adios.module.bad-path";
          message = "module path '${name}' does not start with a slash";
          help = ''module paths should look like "/nixpkgs", which refers to `root.modules.nixpkgs`'';
        }
      else
        foldl' (
          module: tok:
          if !module.modules ? ${tok} then
            error.throw {
              code = "adios.module.no-such-child";
              message = "module path '${tok}' is not a child module of '${module.name or anonymousModuleName}'";
              help = "valid children of '${
                module.name or anonymousModuleName
              }': [${concatStringsSep ", " (attrNames module.modules)}]";
            }
          else
            module.modules.${tok}
        ) module (tail tokens);

  # Resolve required module dependencies for defined config options
  resolveTree =
    scope: moduleNames:
    listToAttrs (
      map
        (x: {
          name = x.key;
          value = getModule scope x.key;
        })
        (genericClosure {
          # Get startSet from passed config
          startSet = map (key: {
            inherit key;
          }) moduleNames;
          # Discover module dependencies
          operator =
            { key }:
            map (input: {
              key = absModulePath key input.path;
            }) (attrValues (getModule scope key).inputs);
        })
    );

  evalModuleTree =
    {
      # Passed options
      options,
      # Resolved modules attrset
      resolution,
      # Previous eval memoisation
      memoArgs ? { },
      memoResults ? { },
    }:
    rec {
      # Computed options/inputs for each module in resolution
      args =
        mapAttrs (
          modulePath: module:
          let
            # Options as raw Results, kept as their own field so a checker can fold
            # every module's option diagnostics together with result.collectAttrs
            # without forcing anything the module's own impl would not.
            optionResults = computeOptions {
              args = args.${modulePath};
              errorPrefix = "while computing ${modulePath} args";
              inherit (module) options;
              passedArgs = options.${modulePath} or { };
            };
          in
          {
            inputs = mapAttrs (_: input: args.${absModulePath modulePath input.path}.options) module.inputs;

            # Map input names to the impl return value of the referenced module
            results = mapAttrs (
              inputName: input:
              let
                depPath = absModulePath modulePath input.path;
              in
              results.${depPath} or (error.throw {
                code = "adios.module.no-impl";
                message = "module '${depPath}' (input '${inputName}' of '${modulePath}') has no impl, so it has no result";
              })
            ) module.inputs;

            options = error.unwrapAttrs optionResults;
            inherit optionResults;
          }
        ) resolution
        // memoArgs;

      inherit options resolution;

      # Module call results for each callable module in resolution
      results =
        listToAttrs (
          concatMap (
            modulePath:
            let
              module = resolution.${modulePath};
            in
            if module ? impl then
              [
                {
                  name = modulePath;
                  value = callFunction module.impl args.${modulePath};
                }
              ]
            else
              [ ]
          ) (attrNames resolution)
        )
        // memoResults;
    };

  computeArgs =
    {
      root,
      module,
      modulePath,
      # Options to be injected
      passedArgs,
    }:
    let
      args = {
        inputs = mapAttrs (
          _: input: (getModule root (absModulePath modulePath input.path)).args.options
        ) module.inputs;

        results = mapAttrs (
          inputName: input:
          let
            dep = getModule root (absModulePath modulePath input.path);
          in
          if dep ? impl then
            callFunction dep.impl dep.args
          else
            error.throw {
              code = "adios.module.no-impl";
              message = "module at input '${inputName}' of '${modulePath}' has no impl, so it has no result";
            }
        ) module.inputs;

        options = error.unwrapAttrs (computeOptions {
          inherit args;
          errorPrefix = "while computing ${modulePath} args";
          inherit (module) options;
          passedArgs = passedArgs.${modulePath} or { };
        });
      };
    in
    args;

  # Apply options to a module tree, returning a new module tree where modules can be called
  # with their inputs already wired up & options partially applied.
  applyTreeOptions =
    {
      # Root module
      root,
      # Passed options
      options,
      # Attrset of computed args from tree eval context
      args,
    }:
    let
      recurse =
        # Path to current module as a list of string
        modulePath':
        # Current module
        module:
        let
          # Create submodule path string
          modulePath = "/" + concatStringsSep "/" modulePath';

          self =
            module
            // {
              # Take args from resolved context if it's available there.
              args =
                args.${modulePath} or (computeArgs {
                  module = self;
                  root = tree';
                  inherit modulePath;
                  passedArgs = options;
                });
              # Recurse into child modules
              modules = mapAttrs (moduleName: recurse (modulePath' ++ [ moduleName ])) module.modules;
            }
            // optionalAttrs (module ? impl) {
              # Wrap module call with computed args
              __functor =
                self: implOptions:
                let
                  passedOptions = options.${modulePath} or { };
                  args =
                    if implOptions == { } then
                      # Reuse existing args if impl isn't being passed anything new
                      self.args
                    else
                      # Re-compute args fixpoint with passed args
                      {
                        inherit (self.args) inputs results;
                        options = error.unwrapAttrs (computeOptions {
                          inherit args;
                          inherit (module) options;
                          errorPrefix = "while calling ${modulePath}";
                          # Concat passed options with options passed to tree eval
                          passedArgs = mergeOptionsUnchecked self.options passedOptions implOptions;
                        });
                      };
                in
                # Call implementation
                callFunction self.impl args;
            };
        in
        self;

      tree' = recurse [ ] root;
    in
    tree';

  mkOverride =
    root: prevEval:
    {
      # Updated options
      options ? { },
      # Whether to allow re-resolvingq
      resolve ? true,
    }:
    optionsType.check options (
      let
        # TODO: Filter nulled out options
        options' = prevEval.options // options;

        # Names of all modules being updated
        moduleNames = attrNames options;

        # Names of all modules being referenced in the new options, but not present
        # in the old module resolution.
        # If this list is non-empty modules have to be re-resolved.
        newModuleNames = filter (name: !prevEval.resolution ? ${name}) moduleNames;

        # Module dependency resolution
        resolution =
          if newModuleNames != [ ] then
            (
              if resolve then
                resolveTree root (attrNames options')
              else
                error.throw {
                  code = "adios.tree.override-disabled";
                  message = "module overriding caused re-resolving, which is disabled";
                  notes = [ "differing modules: ${concatStringsSep " " newModuleNames}" ];
                }
            )
          else
            prevEval.resolution;

        # Resolve which module options/results needs to be invalidated
        diff =
          let
            resolutionNames = attrNames resolution;
          in
          map (result: result.key) (genericClosure {
            startSet = map (key: { inherit key; }) moduleNames;
            operator =
              { key }:
              concatMap (
                name:
                let mod = resolution.${name};
                in if any (input: absModulePath name input.path == key) (attrValues mod.inputs)
                   then [ { key = name; } ]
                   else [ ]
              ) resolutionNames;
          });

        # Overriden eval context
        evalParams = evalModuleTree {
          inherit resolution;
          options = options';
          memoArgs = removeAttrs prevEval.args diff;
          memoResults = removeAttrs prevEval.results diff;
        };
        # Tree context
        tree = applyTreeOptions {
          inherit root;
          options = options';
          inherit (evalParams) args;
        };
      in
      tree
      // {
        # Chained override function
        override = mkOverride root evalParams;
      }
    );

  # Load a module tree recursively from root module
  loadTree =
    unloadedRoot:
    let
      root = loadModule unloadedRoot;
    in
    {
      options ? { },
    }:
    let
      # Overriden eval context
      evalParams =
        let
          resolution = resolveTree root (attrNames options);
        in
        evalModuleTree { inherit resolution options; };
      # Tree context
      tree = applyTreeOptions {
        inherit root options;
        inherit (evalParams) args;
      };
    in
    tree
    // {
      # Chained override function
      override = mkOverride root evalParams;
    };

  # Load a root module and evaluate it against passed options, returning the raw
  # eval context (args, results, resolution) rather than the callable tree. This is
  # the entry point for callers that want the context itself, such as a checker
  # folding optionResults across every module.
  eval =
    unloadedRoot:
    {
      options ? { },
    }:
    let
      root = loadModule unloadedRoot;
      resolution = resolveTree root (attrNames options);
    in
    evalModuleTree { inherit resolution options; };

  adios =
    (loadModule {
      name = "adios";
      inherit types lib;
    })
    // {
      # Overwrite default functor with one that _does not_ do type checking.
      # `load` does it's own type checking.
      __functor = _: loadTree;

      # Raw evaluation entry points, for callers that resolve and evaluate a module
      # tree themselves.
      inherit
        eval
        loadModule
        resolveTree
        evalModuleTree
        ;
    };

in
adios
