# Haskell packages without Cabal: each module is a content-addressed derivation, whose inputs are the interfaces that it can see. A package is what its directory's `package.nix` says:
#
#     {
#       depends = [ "text" ];                       # of the library in src/, by their names in `scope`. All have base.
#       extensions = [ "DeriveAnyClass" ];          # besides ../dialect.nix
#       cSources = [ ./cbits/goat.c ];
#       path = [ pkgs.git ];                        # programs that splices look for
#       programs.goat = { depends = [ ]; };         # in app/, or in `directory`
#       tests = { depends = [ "tasty" ]; };         # in test/
#     }
{
  pkgs,
  # whose GHC compiles
  haskellPackages,
  # where packages are looked up
  scope,
  optimise ? true,
  # whether there are static libraries, and programs of them
  static ? true,
}:
let
  inherit (pkgs) lib;
  inherit (haskellPackages) ghc;
  dialect = import ../dialect.nix;
  libraryDirectory = "lib/${ghc.haskellCompilerName}/lib";
  packageDirectory = "${libraryDirectory}/package.conf.d";
  way = if static then "" else "dyn_";
  addressed = {
    __contentAddressed = true;
    outputHashMode = "recursive";
    outputHashAlgo = "sha256";
    # Asking the caches for each takes longer than to build it.
    allowSubstitutes = false;
  };

  compiler = pkgs.runCommandCC "compile-module" { nativeBuildInputs = [ ghc ]; } ''
    mkdir -p $out/bin
    ghc -O -Wall -Werror -dynamic -threaded -rtsopts -with-rtsopts=-A64M -package ghc -X${dialect.language} ${
      toString (map (extension: "-X${extension}") dialect.extensions)
    } -outputdir . ${./compile.hs} -o $out/bin/compile-module
  '';

  # Those of the packages that don't come with GHC.
  librariesOf =
    names: lib.filter (package: package.isHaskellLibrary or false) (map (name: scope.${name}) names);

  # The registrations of these packages and of all that they need, each as `part` of it has them.
  packageDatabase =
    part: libraries:
    pkgs.runCommand "packages" (addressed // { nativeBuildInputs = [ ghc ]; }) ''
      mkdir $out
      for package in ${
        toString (
          map part (lib.filter (package: package.isHaskellLibrary or false) (lib.closePropagation libraries))
        )
      }; do
        [ ! -d $package/${packageDirectory} ] || cp -f $package/${packageDirectory}/*.conf $out
      done
      ghc-pkg --package-db=$out recache
    '';

  # What modules are compiled against: whole packages if code of theirs runs meanwhile, and else only the interfaces of ours, which most changes leave as they were.
  databasesOf = libraries: {
    database = packageDatabase lib.id libraries;
    interfaceDatabase = packageDatabase (package: package.interfaces or package) libraries;
  };

  # The Haskell files of a directory, by module.
  sourcesIn =
    directory:
    lib.listToAttrs (
      map (
        file:
        lib.nameValuePair
          (lib.replaceStrings [ "/" ] [ "." ] (
            lib.removeSuffix ".hs" (lib.removePrefix "${toString directory}/" (toString file))
          ))
          {
            text = builtins.readFile file;
            source = builtins.path {
              path = file;
              name = baseNameOf file;
            };
          }
      ) (lib.filter (lib.hasSuffix ".hs") (lib.filesystem.listFilesRecursive directory))
    );

  # The same of texts.
  sourcesOf = lib.mapAttrs (
    module: text: {
      inherit text;
      source = builtins.toFile "${module}.hs" text;
    }
  );

  linkedWith =
    { depends, database, ... }:
    "-optl-fuse-ld=mold -optl-B${pkgs.mold}/bin -hide-all-packages -package-db ${database} ${
      toString (map (package: "-package=${package}") depends)
    }";

  # What one-shot GHC is given for every module of a package.
  flagsOf =
    database:
    {
      unit,
      depends,
      extensions,
      ...
    }:
    [
      (if optimise then "-O" else "-O0")
      "-haddock"
      "-fobject-determinism"
      "-split-sections"
      "-this-unit-id"
      unit
      "-hide-all-packages"
      "-package-db"
      database
      "-X${dialect.language}"
    ]
    ++ (
      if static then
        [ "-dynamic-too" ]
      else
        [
          "-dynamic"
          "-osuf"
          "dyn_o"
          "-hisuf"
          "dyn_hi"
        ]
    )
    ++ dialect.ghcOptions
    ++ [
      "-fno-diagnostics-show-caret"
      "-fprint-error-index-links=never"
    ]
    ++ map (extension: "-X${extension}") (dialect.extensions ++ extensions)
    ++ map (package: "-package=${package}") depends;

  # A derivation for each of the sources, by module. `others` are modules that these may import.
  modulesOf =
    unit:
    {
      sources,
      others ? { },
      embedded ? { },
    }:
    let
      modules = others // lib.mapAttrs compile sources;
      compile =
        name:
        { text, source }:
        let
          # Those of these modules that the pattern ends with.
          named =
            pattern:
            lib.unique (
              lib.concatMap (part: lib.optional (lib.isList part && modules ? ${lib.last part}) (lib.last part)) (
                builtins.split pattern text
              )
            );
          imports = named "\nimport +(safe +)?(qualified +)?([A-Z][A-Za-z0-9_.]*)";
          plugins = named "-fplugin=([A-Z][A-Za-z0-9_.]*)";
          has = pattern: lib.length (builtins.split pattern text) > 1;
          splices =
            has "\\[[a-zA-Z.]+\\|"
            || (lib.elem "TemplateHaskell" unit.extensions || has "TemplateHaskell") && has "\\$\\(?[a-z(]";
          # What runs while the module is compiled is loaded with all that it needs.
          run =
            lib.optionals splices (map (import: modules.${import}) imports)
            ++ map (plugin: modules.${plugin}) plugins;
        in
        derivation (
          addressed
          // {
            inherit
              name
              source
              static
              ;
            flags = flagsOf (if splices || plugins != [ ] then unit.database else unit.interfaceDatabase) unit;
            inherit (pkgs.stdenv.hostPlatform) system;
            builder = "${compiler}/bin/compile-module";
            outputs = [
              "interface"
              "object"
              "documented"
            ];
            libdir = "${ghc}/${libraryDirectory}";
            PATH = lib.makeBinPath (unit.path ++ [ pkgs.stdenv.cc ]);
            embedded = embedded.${name} or [ ];
            imports = map (import: modules.${import}.interface) (imports ++ plugins);
            loaded = map (module: "${module.interface} ${module.object}") (closure run);
          }
        )
        // {
          imports = map (import: modules.${import}) imports;
        };
    in
    lib.mapAttrs (name: _: modules.${name}) sources;

  # The modules and all that they import.
  closure =
    modules:
    map (node: node.module) (
      lib.genericClosure {
        startSet = map (module: {
          key = module.name;
          inherit module;
        }) modules;
        operator =
          { module, ... }:
          map (module: {
            key = module.name;
            inherit module;
          }) module.imports;
      }
    );

  objectsOf = way: lib.concatMapStringsSep " " (module: "${module.object}/${module.name}.${way}o");

  # More modules beside a library's own, which they may import, for its programs and tests.
  extend =
    base:
    {
      sources,
      depends ? [ ],
    }:
    let
      needed = lib.unique (base.depends ++ depends);
      unit = {
        inherit (base) unit extensions path;
        depends = needed;
      }
      // (
        if lib.all (name: lib.elem name base.depends) depends then
          { inherit (base) database interfaceDatabase; }
        else
          databasesOf (librariesOf needed)
      );
    in
    unit
    // {
      library = base.library or base;
      modules =
        base.modules
        // modulesOf unit {
          inherit sources;
          others = base.modules;
        };
    };

  # Leaves only the paths of the libraries that they load in the linked files, and not those of the objects.
  slim = files: "strip -S ${files}; patchelf --shrink-rpath ${files}";

  # A program, linked from the module Main and what it needs. One that interprets is dynamic, as it would load a second copy of every library otherwise.
  link =
    extended@{ library, modules, ... }:
    {
      name,
      options,
      interprets ? false,
    }:
    let
      needed = closure [ modules.Main ];
      library' = "${library}/${libraryDirectory}/${library.unit}";
    in
    pkgs.runCommandCC name
      (
        addressed
        // {
          nativeBuildInputs = [ ghc ];
          meta.mainProgram = name;
        }
      )
      ''
        mkdir -p $out/bin
        ghc ${linkedWith extended} ${lib.escapeShellArgs options} -o $out/bin/${name} ${
          if interprets || !static then
            "-dynamic ${
              objectsOf "dyn_" (lib.filter (module: !library.modules ? ${module.name}) needed)
            } ${library'}/libHS${library.unit}-ghc${ghc.version}.so -optl-Wl,-rpath,${library'}"
          else
            "${objectsOf "" needed} ${library.objectsOfC}"
        }
        ${slim "$out/bin/${name}"}
      '';

  # Scripts that run the tests, whose arguments are tasty's, by name: one for each module *Spec with its `tests`, which `suite` of a module Suite runs if there is one, or one for a Main.
  testsOf =
    library: root:
    {
      depends ? [ ],
      options ? [ ],
      # other directories with modules that they import
      beside ? [ ],
      # what they read, beside the files in test
      files ? [ ],
      # programs on the PATH
      path ? [ ],
      environment ? { },
      # those of single modules, instead
      environments ? { },
      # whether they make sessions of replumb's, which load the package
      interprets ? false,
      # whether the package's programs are on the PATH too
      withPrograms ? false,
      ...
    }:
    let
      ours = sourcesIn (root + "/test");
      extended = extend library {
        sources = removeAttrs (lib.mergeAttrsList (map sourcesIn beside)) [ "Main" ] // ours;
        inherit depends;
      };
      read = lib.fileset.toSource {
        inherit root;
        fileset = lib.fileset.unions (
          [ (lib.fileset.fileFilter (file: !file.hasExt "hs") (root + "/test")) ] ++ files
        );
      };
      script =
        name: tested:
        let
          own = {
            inherit path environment;
          }
          // environments.${name} or { };
          linked = link tested {
            inherit name interprets;
            options = [
              "-threaded"
              "-rtsopts"
            ]
            ++ options;
          };
        in
        pkgs.writeShellScriptBin name ''
          # In memory, as the ledgers of tests wait for the disk otherwise.
          export TMPDIR=$(mktemp --directory --tmpdir=/dev/shm)
          trap 'chmod -R u+w "$TMPDIR"; rm -rf "$TMPDIR"' EXIT
          cp -r ${read} "$TMPDIR/source"
          chmod -R u+w "$TMPDIR/source"
          cd "$TMPDIR/source"
          mkdir "$TMPDIR"/{home,cache,data}
          export HOME=$TMPDIR/home XDG_CACHE_HOME=$TMPDIR/cache XDG_DATA_HOME=$TMPDIR/data XDG_RUNTIME_DIR=$TMPDIR LANG=C.UTF-8
          export PATH=${
            lib.makeBinPath (lib.optionals withPrograms (lib.attrValues library.programs) ++ own.path)
          }:$PATH
          ${lib.toShellVars own.environment}
          ${lib.optionalString (own.environment != { }) "export ${toString (lib.attrNames own.environment)}"}
          ${lib.optionalString interprets ''
            export NIX_GHC_LIBDIR=${ghc}/${libraryDirectory} GHC_PACKAGE_PATH=${
              packageDatabase lib.id ([ library ] ++ librariesOf extended.depends)
            }:
          ''}${linked}/bin/${name} --color=never "$@"
        ''
        // {
          compiled = tested.modules.Main.object;
        };
      specs = lib.filter (lib.hasSuffix "Spec") (lib.attrNames ours);
    in
    if extended.modules ? Main then
      { "${library.pname}-spec" = script "${library.pname}-spec" extended; }
    else
      lib.genAttrs specs (
        spec:
        script spec (
          extend extended {
            sources = sourcesOf {
              Main = ''
                module Main (main) where
                import ${
                  if extended.modules ? Suite then "Suite (suite)" else "Test.Tasty qualified as Suite (defaultMain)"
                }
                import ${spec} (tests)
                main :: IO ()
                main = ${if extended.modules ? Suite then "suite" else "Suite.defaultMain"} tests
              '';
            };
          }
        )
      );

  # One runs again only if what it is linked from changed.
  run =
    script:
    pkgs.runCommand "${script.name}-run" addressed ''
      ${lib.getExe script}
      touch $out
    '';
in
# The library of the package in the directory, registered as those of nixpkgs are, with its `programs`, its `tests` as scripts, and `tested`, which has run them.
name: root:
{
  depends,
  extensions ? [ ],
  generated ? { },
  embedded ? { },
  path ? [ ],
  cSources ? [ ],
  programs ? { },
  tests ? null,
}:
let
  version = "0.1.0.0";
  unit = "${name}-${version}";
  depends' = [ "base" ] ++ depends;
  libraries = librariesOf depends';
  described = {
    inherit unit extensions path;
    depends = depends';
  }
  // databasesOf libraries;
  modules = modulesOf described {
    sources = sourcesIn (root + "/src") // sourcesOf generated;
    inherit embedded;
  };
  fromC = pkgs.runCommandCC "${name}-c" addressed ''
    mkdir $out
    ${lib.concatMapStrings (
      source: "$CC -O2 -fPIC -c ${source} -o $out/${baseNameOf source}.o\n"
    ) cSources}
  '';
  objectsOfC = lib.concatMapStringsSep " " (source: "${fromC}/${baseNameOf source}.o") cSources;
  all = lib.attrValues modules;
  # The interfaces that modules have as `part`, in $library.
  copied = part: ''
    library=$out/${libraryDirectory}/${unit}
    mkdir -p $library $out/${packageDirectory}
    for interface in ${toString (map (module: module.${part}) all)}; do
      path=$library/$(< $interface/path)
      mkdir -p $(dirname $path)
      for file in $interface/module.*; do cp --no-preserve=mode $file $path.''${file##*.}; done
    done
  '';
  registered = database: ''
    needed=()
    for package in ${toString depends'}; do
      needed+=($(ghc-pkg --global --package-db=${database} field $package id --simple-output))
    done
    cat > $out/${packageDirectory}/${unit}.conf <<EOF
    name: ${name}
    version: ${version}
    visibility: public
    id: ${unit}
    key: ${unit}
    exposed: True
    exposed-modules: ${toString (lib.attrNames modules)}
    import-dirs: $library
    library-dirs: $library
    dynamic-library-dirs: $library
    hs-libraries: HS${unit}
    depends: ''${needed[@]}
    EOF
  '';
  library =
    pkgs.runCommandCC unit
      (
        addressed
        // {
          pname = name;
          inherit version;
          nativeBuildInputs = [ ghc ];
          propagatedBuildInputs = libraries;
          passthru = described // {
            inherit modules objectsOfC;
            isHaskellLibrary = true;
            # What modules of other packages are compiled against.
            interfaces = pkgs.runCommand "${unit}-interfaces" (addressed // { nativeBuildInputs = [ ghc ]; }) (
              copied "interface" + registered described.interfaceDatabase
            );
            programs = lib.mapAttrs (
              program:
              {
                directory ? root + "/app",
                depends ? [ ],
                options ? [ "-threaded" ],
                interprets ? false,
              }:
              link
                (extend library {
                  sources = sourcesIn directory;
                  inherit depends;
                })
                {
                  name = program;
                  inherit options interprets;
                }
            ) programs;
            tests = if tests == null then { } else testsOf library root tests;
            # but for `tests.outside`, which need what a build doesn't have, and `tests.slow`: those are only compiled
            tested = pkgs.runCommand "${name}-tested" {
              allowSubstitutes = false;
              runs = lib.mapAttrsToList (
                spec: script:
                if lib.elem spec (tests.outside or [ ] ++ tests.slow or [ ]) then script.compiled else run script
              ) library.tests;
            } "touch $out";
            slow = tests.slow or [ ];
            testedSlowly = pkgs.runCommand "${name}-tested-slowly" {
              allowSubstitutes = false;
              runs = map run (lib.attrVals (tests.slow or [ ]) library.tests);
            } "touch $out";
            inherit root;
            # of all that is in the directory
            needs = lib.unique (
              depends
              ++ lib.concatMap (part: part.depends or [ ]) (
                lib.attrValues programs ++ lib.optional (tests != null) tests
              )
            );
          };
        }
      )
      ''
        ${copied "documented"}
        ${lib.optionalString static "ar qcs $library/libHS${unit}.a ${objectsOf "" all} ${objectsOfC}"}
        ghc -shared -dynamic -this-unit-id ${unit} ${linkedWith described} ${objectsOf "dyn_" all} ${objectsOfC} -o $library/libHS${unit}-ghc${ghc.version}.so
        ${slim "$library/*.so"}
        ${registered described.database}
        mkdir $out/nix-support
        echo ${toString libraries} > $out/nix-support/propagated-build-inputs
      '';
in
library
