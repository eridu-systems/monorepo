# uBlock Origin Lite's styles and scriptlets for QtWebEngine, in its "complete" mode. QtWebEngine has no chrome.scripting, so what the extension registers through it is in the manifest here, and it loads no declarative rules, so requests are left to qutebrowser's own blocker.
{
  pkgs,
  lib,
  src,
}:
let
  json = file: lib.importJSON "${src}/chromium/${file}.json";
  rulesets = lib.filter (r: r.enabled) (json "rulesets/ruleset-details");
  # [[id, details]], of the enabled rulesets
  enabled = file: lib.filter (e: lib.any (r: r.id == lib.head e) rulesets) (json "rulesets/${file}");

  css =
    kind:
    lib.filter (id: id != null) (map (r: if (r.css.${kind} or 0) > 0 then r.id else null) rulesets);
  specific = css "specific";

  everywhere = {
    all_frames = true;
    matches = [ "<all_urls>" ];
  };
  hosts =
    key:
    map (host: "*://*.${host}/*") (
      lib.concatMap (e: (lib.last e).${key} or [ ]) (enabled "generic-details")
    );

  scriptlets =
    world:
    let
      directory = "rulesets/scripting/scriptlet/${lib.toLower world}";
      ids = map lib.head (lib.filter (e: lib.last e ? ${world}) (enabled "scriptlet-details"));
    in
    everywhere
    // {
      inherit world;
      run_at = "document_start";
      match_origin_as_fallback = true;
      js = map (name: "${directory}/${name}.js") ([ "scriptlet-begin" ] ++ ids ++ [ "scriptlet-end" ]);
    };

  styles =
    scripts:
    [
      "css-api.js"
      "js/scripting/isolated-api.js"
    ]
    ++ scripts;
  generic = everywhere // {
    run_at = "document_idle";
    js = styles (
      map (id: "rulesets/scripting/generic/${id}.js") (css "generic") ++ [ "js/scripting/css-generic.js" ]
    );
  };

  manifest = {
    manifest_version = 3;
    name = "uBlock Origin Lite";
    inherit (json "manifest") version;
    permissions = [
      "storage"
      "unlimitedStorage"
    ];
    host_permissions = [ "<all_urls>" ];
    background.service_worker = "background.js";
    content_scripts = [
      (scriptlets "MAIN")
      (scriptlets "ISOLATED")
      (
        everywhere
        // {
          run_at = "document_start";
          js = styles (
            map (id: "rulesets/scripting/specific/${id}.js") specific
            ++ [
              "js/scripting/css-procedural-api.js"
              "js/scripting/css-specific.js"
            ]
          );
        }
      )
      (generic // { exclude_matches = hosts "unhide"; })
      (generic // { matches = hosts "hide"; })
    ];
  };

  # upstream's has the service worker insert them, with chrome.scripting
  cssAPI = pkgs.writeText "css-api.js" ''
    self.cssAPI ??= {
      insert(css) {
        const sheet = new CSSStyleSheet();
        sheet.replaceSync(css);
        document.adoptedStyleSheets.push(sheet);
      },
    };
  '';

  # It runs once per extension ID, which is of the path in the store. The cache is css-specific.js's, of pages that were faster than this.
  background = pkgs.writeText "background.js" ''
    (async () => {
      await chrome.storage.session.setAccessLevel({ accessLevel: "TRUSTED_AND_UNTRUSTED_CONTEXTS" });
      for (const id of ${builtins.toJSON specific}) {
        const response = await fetch(`/rulesets/scripting/specific/''${id}.json`);
        await chrome.storage.local.set({ [`css.specific.''${id}`]: await response.json() });
      }
      await chrome.storage.session.clear();
    })();
  '';
in
# copied, as Chromium follows no links out of an extension
pkgs.runCommand "ublock-origin-lite-${manifest.version}" { } ''
  mkdir -p $out/js $out/rulesets
  cp -r ${src}/chromium/js/scripting $out/js
  cp -r ${src}/chromium/rulesets/scripting $out/rulesets
  cp ${src}/chromium/LICENSE.txt $out
  cp ${cssAPI} $out/css-api.js
  cp ${background} $out/background.js
  cp ${pkgs.writeText "manifest.json" (builtins.toJSON manifest)} $out/manifest.json
''
