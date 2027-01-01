# Firefox and qutebrowser, with their settings and the theme's colours, and Discord in a Firefox of its own.
{
  pkgs,
  lib,
  private,
  wrappers,
  theme,
  color,
  userDirs,
  apps,
  ...
}:
let
  c = color.hashAll theme.roles;
  inherit (private) searchEngines;

  scrollbarWidth = 3;

  # Firefox's choices, in qutebrowser's terms, and its chrome's colours. None of
  # the colours is a gradient: the settings that default to one (hints, the
  # download bar) either name a flat colour or have their interpolation
  # switched off, and the tab indicator is not drawn at all.
  qutebrowserSettings = {
    "url.searchengines" =
      let
        url = e: lib.replaceStrings [ "{searchTerms}" ] [ "{}" ] e.url;
      in
      lib.listToAttrs (map (e: lib.nameValuePair "@${e.alias}" (url e)) searchEngines.all)
      // {
        DEFAULT = url (lib.findFirst (e: e.name == searchEngines.default) null searchEngines.all);
      };
    "url.default_page" = "about:blank";
    "url.start_pages" = [ "about:blank" ];
    # the address bar suggests nothing
    "completion.open_categories" = [ ];
    "downloads.location.directory" = userDirs.download;
    "downloads.location.prompt" = false;
    "downloads.remove_finished" = 5000;
    "content.autoplay" = false;
    "content.pdfjs" = true;
    "content.blocking.method" = "both";
    # uBlock Origin's defaults. The engine reads neither cosmetic filters nor
    # scriptlets, nor !#include, which is why uBO's lists are the assembled .min
    # files rather than the sources.
    "content.blocking.adblock.lists" =
      map (l: "https://ublockorigin.github.io/uAssets/filters/${l}.min.txt") [
        "filters"
        "privacy"
        "badware"
        "unbreak"
        "quick-fixes"
      ]
      ++ [
        "https://easylist.to/easylist/easylist.txt"
        "https://easylist.to/easylist/easyprivacy.txt"
        "https://pgl.yoyo.org/adservers/serverlist.php?hostformat=adblockplus&showintro=0&mimetype=plaintext"
      ];
    "auto_save.session" = true;
    "tabs.position" = "left";
    "tabs.title.format" = "{audio}{current_title}";
    "statusbar.position" = "top";
    "statusbar.widgets" = [
      "search_match"
      "url"
      "keypress"
      "scroll"
      "progress"
    ];
    "completion.shrink" = true;

    "content.user_stylesheets" = [
      (pkgs.writeText "qutebrowser-user.css" ''
        :focus {
          outline: none !important;
        }
        /* pages get the stock black on white, since a page that names only
           one of the two expects the other to be the default; an empty
           document such as about:blank stays dark. :where keeps any rule
           of the page's own ahead of this one. */
        :where(body:empty) {
          background: ${c.background};
        }
        /* a page naming either of the standard properties switches the
           ::-webkit-scrollbar ones off */
        * {
          scrollbar-width: auto !important;
          scrollbar-color: auto !important;
        }
        ::-webkit-scrollbar {
          width: ${toString scrollbarWidth}px !important;
          height: ${toString scrollbarWidth}px !important;
          background: transparent !important;
        }
        ::-webkit-scrollbar-thumb {
          background: ${c.foreground} !important;
          border: none !important;
          border-radius: 0 !important;
        }
        ::-webkit-scrollbar-corner {
          background: transparent !important;
        }
        ::-webkit-scrollbar-button {
          display: none !important;
        }
      '')
    ];
    # overlay scrollbars ignore the stylesheet
    "scrolling.bar" = "always";
    "completion.scrollbar.width" = scrollbarWidth;
    # the handle's border, on every side
    "completion.scrollbar.padding" = 0;

    "fonts.default_family" = theme.fonts.mono.family;
    "fonts.default_size" = "${toString theme.fonts.mono.size}pt";
    "fonts.prompts" = "default_size default_family";
    "fonts.tabs.selected" = "bold default_size default_family";
    "fonts.web.family.sans_serif" = theme.fonts.sansSerif.family;
    "fonts.web.family.serif" = theme.fonts.serif.family;
    "fonts.web.family.fixed" = theme.fonts.mono.family;

    "colors.webpage.preferred_color_scheme" = "dark";

    # the chrome is see-through, as the terminal is; the blur comes from niri's
    # window-rule. The selected tab is marked by weight alone.
    "window.transparent" = true;
    "colors.tabs.bar.bg" = "transparent";
    "colors.tabs.odd.bg" = "transparent";
    "colors.tabs.even.bg" = "transparent";
    "colors.tabs.odd.fg" = c.dim;
    "colors.tabs.even.fg" = c.dim;
    "colors.tabs.selected.odd.bg" = "transparent";
    "colors.tabs.selected.even.bg" = "transparent";
    "colors.tabs.selected.odd.fg" = c.foreground;
    "colors.tabs.selected.even.fg" = c.foreground;
    "colors.tabs.pinned.odd.bg" = "transparent";
    "colors.tabs.pinned.even.bg" = "transparent";
    "colors.tabs.pinned.odd.fg" = c.dim;
    "colors.tabs.pinned.even.fg" = c.dim;
    "colors.tabs.pinned.selected.odd.bg" = "transparent";
    "colors.tabs.pinned.selected.even.bg" = "transparent";
    "colors.tabs.pinned.selected.odd.fg" = c.foreground;
    "colors.tabs.pinned.selected.even.fg" = c.foreground;
    "tabs.indicator.width" = 0;

    "colors.statusbar.normal.bg" = "transparent";
    "colors.statusbar.normal.fg" = c.foreground;
    "colors.statusbar.command.bg" = "transparent";
    "colors.statusbar.command.fg" = c.foreground;
    "colors.statusbar.insert.bg" = "transparent";
    "colors.statusbar.insert.fg" = c.foreground;
    "colors.statusbar.passthrough.bg" = "transparent";
    "colors.statusbar.passthrough.fg" = c.foreground;
    "colors.statusbar.caret.bg" = "transparent";
    "colors.statusbar.caret.fg" = c.foreground;
    "colors.statusbar.caret.selection.bg" = "transparent";
    "colors.statusbar.caret.selection.fg" = c.foreground;
    "colors.statusbar.command.private.bg" = c.surface;
    "colors.statusbar.command.private.fg" = c.foreground;
    "colors.statusbar.progress.bg" = c.foreground;
    "colors.statusbar.url.fg" = c.dim;
    "colors.statusbar.url.success.http.fg" = c.dim;
    "colors.statusbar.url.success.https.fg" = c.dim;
    "colors.statusbar.url.hover.fg" = c.dim;
    "colors.statusbar.url.warn.fg" = c.accent;
    "colors.statusbar.url.error.fg" = c.error;

    # popups read as one block, as Firefox's do: same fill, same border
    "colors.completion.fg" = c.foreground;
    "colors.completion.odd.bg" = c.surface;
    "colors.completion.even.bg" = c.surface;
    "colors.completion.category.fg" = c.foreground;
    "colors.completion.category.bg" = c.background;
    "colors.completion.category.border.top" = c.background;
    "colors.completion.category.border.bottom" = c.background;
    "colors.completion.item.selected.fg" = c.foreground;
    "colors.completion.item.selected.bg" = c.raised;
    "colors.completion.item.selected.border.top" = c.raised;
    "colors.completion.item.selected.border.bottom" = c.raised;
    "colors.completion.match.fg" = c.accent;
    "colors.completion.item.selected.match.fg" = c.accent;
    "colors.completion.scrollbar.fg" = c.foreground;
    "colors.completion.scrollbar.bg" = c.background;

    "colors.contextmenu.menu.bg" = c.surface;
    "colors.contextmenu.menu.fg" = c.foreground;
    "colors.contextmenu.selected.bg" = c.raised;
    "colors.contextmenu.selected.fg" = c.foreground;
    "colors.contextmenu.disabled.bg" = c.surface;
    "colors.contextmenu.disabled.fg" = c.dim;
    "colors.tooltip.bg" = c.surface;
    "colors.tooltip.fg" = c.foreground;

    "colors.prompts.bg" = c.background;
    "colors.prompts.fg" = c.foreground;
    "colors.prompts.border" = "1px solid ${c.surface}";
    "colors.prompts.selected.bg" = c.surface;
    "colors.prompts.selected.fg" = c.foreground;
    "prompt.radius" = 0;

    "colors.keyhint.bg" = c.surface;
    "colors.keyhint.fg" = c.foreground;
    "colors.keyhint.suffix.fg" = c.accent;

    "colors.messages.info.bg" = c.surface;
    "colors.messages.info.fg" = c.foreground;
    "colors.messages.info.border" = c.surface;
    "colors.messages.warning.bg" = c.background;
    "colors.messages.warning.fg" = c.accent;
    "colors.messages.warning.border" = c.background;
    "colors.messages.error.bg" = c.background;
    "colors.messages.error.fg" = c.error;
    "colors.messages.error.border" = c.background;

    "colors.hints.bg" = c.accent;
    "colors.hints.fg" = c.background;
    "colors.hints.match.fg" = c.raised;
    "hints.border" = "1px solid ${c.accent}";

    "colors.downloads.bar.bg" = c.background;
    "colors.downloads.start.bg" = c.surface;
    "colors.downloads.start.fg" = c.foreground;
    "colors.downloads.stop.bg" = c.surface;
    "colors.downloads.stop.fg" = c.foreground;
    "colors.downloads.error.bg" = c.background;
    "colors.downloads.error.fg" = c.error;
    "colors.downloads.system.bg" = "none";
    "colors.downloads.system.fg" = "none";
  };

  # CSS cannot select on overflow, so `f` runs this before hinting, and
  # hints.selectors picks up what it marks. tabindex makes a click focus the
  # element, which is what points `:scroll`'s arrow-key presses at it.
  qutebrowserTagScrollable = pkgs.writeText "tag-scrollable.js" ''
    (() => {
      for (const e of document.querySelectorAll("[data-qute-scrollable]")) {
        e.removeAttribute("data-qute-scrollable");
      }
      const scrolls = (overflow, content, box) =>
        (overflow === "auto" || overflow === "scroll") && content > box;
      for (const e of document.querySelectorAll("body *")) {
        const s = getComputedStyle(e);
        if (
          scrolls(s.overflowY, e.scrollHeight, e.clientHeight) ||
          scrolls(s.overflowX, e.scrollWidth, e.clientWidth)
        ) {
          e.setAttribute("data-qute-scrollable", "");
          if (!e.hasAttribute("tabindex")) e.tabIndex = -1;
        }
      }
    })();
  '';

  qutebrowserIsBare = pkgs.writeText "is-bare.js" ''
    [document.documentElement, document.body].every((e) => {
      const s = e && getComputedStyle(e);
      return !s || (s.backgroundColor === "rgba(0, 0, 0, 0)" && s.backgroundImage === "none");
    });
  '';

  # YouTube serves its ads from its own hosts, which leaves nothing for the
  # network blocker, and uBO's scriptlets for it are what qutebrowser lacks.
  # So this skips them in the player instead: a video ad is jumped to its end,
  # muted while it lasts, and its skip button pressed whenever it appears.
  qutebrowserUserscripts = pkgs.writeTextDir "youtube-ads.js" ''
    // ==UserScript==
    // @name        youtube-ads
    // @match       *://*.youtube.com/*
    // @run-at      document-start
    // ==/UserScript==
    (() => {
      const style = document.createElement("style");
      style.textContent = `
        #masthead-ad, #player-ads, ytd-ad-slot-renderer,
        ytd-in-feed-ad-layout-renderer, ytd-banner-promo-renderer,
        ytd-statement-banner-renderer, ytd-promoted-sparkles-web-renderer,
        ytd-engagement-panel-section-list-renderer[target-id="engagement-panel-ads"],
        .ytp-ad-overlay-container { display: none !important; }
      `;
      document.documentElement.append(style);

      const skip = () => {
        const player = document.querySelector(".html5-video-player");
        const video = player?.querySelector("video");
        if (!video) return;
        // the same <video> plays the ad and then the video, so the mute
        // state from before the ad is kept on it to be put back afterwards
        if (player.classList.contains("ad-showing")) {
          video.dataset.mutedBeforeAd ??= String(video.muted);
          video.muted = true;
          if (Number.isFinite(video.duration)) video.currentTime = video.duration;
          document
            .querySelector(".ytp-skip-ad-button, .ytp-ad-skip-button, .ytp-ad-skip-button-modern")
            ?.click();
        } else if (video.dataset.mutedBeforeAd !== undefined) {
          video.muted = video.dataset.mutedBeforeAd === "true";
          delete video.dataset.mutedBeforeAd;
        }
      };
      new MutationObserver(skip).observe(document, {
        subtree: true,
        childList: true,
        attributes: true,
        attributeFilter: ["class"],
      });
    })();
  '';

  # A middle click still opens a link: that is the default of `auxclick`.
  qutebrowserNoMiddlePaste = pkgs.writeTextDir "no-middle-paste.js" ''
    // ==UserScript==
    // @name        no-middle-paste
    // @include     *
    // @run-at      document-start
    // ==/UserScript==
    addEventListener("mouseup", (e) => e.button === 1 && e.preventDefault(), true);
  '';

  # Chromium's own block, which `content.autoplay` is, lets whatever is muted play, and everything once the page was clicked. Here each video waits for a click or a key of its own, and keeps it until the page has another address, so that no next video follows.
  qutebrowserNoAutoplay = pkgs.writeTextDir "no-autoplay.js" ''
    // ==UserScript==
    // @name            no-autoplay
    // @include         *
    // @run-at          document-start
    // @qute-js-world   main
    // ==/UserScript==
    (() => {
      const started = new WeakMap();
      const may = (media) => {
        if (navigator.userActivation.isActive) started.set(media, location.href);
        return started.get(media) === location.href;
      };
      const { play } = HTMLMediaElement.prototype;
      HTMLMediaElement.prototype.play = function () {
        return may(this)
          ? play.call(this)
          : Promise.reject(new DOMException("It wasn't asked for.", "NotAllowedError"));
      };
      // those with the attribute, or the browser's own controls, play without the call
      addEventListener("play", ({ target }) => may(target) || target.pause(), true);
    })();
  '';

  # Firefox's chrome, in the theme's greys. It is registered from the store by
  # the autoconfig script below rather than copied into the profile as
  # userChrome.css, so nothing here depends on a writeable $HOME.
  #
  # These are the design-system tokens the chrome's own CSS reads, which is what
  # keeps this to a colour table instead of a pile of widget selectors. They are
  # also version-specific: the names change between releases, and on Linux the
  # ones left unset resolve to GTK's system colours rather than to anything of
  # Firefox's own — so if the chrome starts looking like the GTK theme again,  # the names have moved. They live in `design-system/tokens-*.css` inside
  # firefox's two omni.ja archives.
  #
  # The @-moz-document guard is what confines a globally registered sheet to
  # Firefox's own documents — it is disabled for page content and enabled for
  # user sheets, which is the whole reason this technique still works.
  chromeCss = pkgs.writeText "firefox-chrome.css" ''
    @-moz-document url-prefix("chrome:"), url-prefix("about:") {
      :root {
        /* whatever is left over resolves against this rather than against GTK */
        color-scheme: dark !important;

        /* the foundation: in-content pages, dialogs, menu contents */
        --background-color-canvas: ${c.background} !important;
        --background-color-box: ${c.surface} !important;
        --background-color-box-info: ${c.surface} !important;
        --text-color: ${c.foreground} !important;
        --text-color-deemphasized: ${c.dim} !important;
        --link-color: ${c.accent} !important;
        --link-color-hover: ${c.accent} !important;
        --link-color-active: ${c.accent} !important;
        --color-accent-primary: ${c.accent} !important;
        --color-accent-primary-hover: ${c.accent} !important;
        --color-accent-primary-active: ${c.accent} !important;
        --button-background-color-primary: ${c.accent} !important;
        --button-text-color-primary: ${c.background} !important;
        --focus-outline-color: ${c.accent} !important;

        /* whatever the pointer is over, wherever it is */
        --button-background-color-hover: ${c.raised} !important;
        --button-background-color-ghost-hover: ${c.raised} !important;
        --button-background-color-menu-hover: ${c.raised} !important;
        --button-text-color-menu-hover: ${c.foreground} !important;
        --urlbarview-background-color-hover: ${c.raised} !important;
        --urlbarview-background-color-selected: ${c.raised} !important;

        /* controls: buttons, text fields, checkboxes. Each of these resolves
           to a GTK colour when it is not named, and the chrome derives the
           rest from them — a checkbox's fill is the button's. The unchecked
           checkbox gets the brighter border, since its whole state is that
           edge. */
        --button-background-color: ${c.raised} !important;
        --button-text-color: ${c.foreground} !important;
        /* the search-mode dropdown in the address bar is the muted kind */
        --button-background-color-muted: ${c.surface} !important;
        /* the same press the toolbar buttons get: the fill does not change,
           the outline appears. Ghost and menu buttons derive from these. */
        --button-background-color-active: ${c.raised} !important;
        --button-border-color-active: ${c.dim} !important;
        --border-color: ${c.raised} !important;
        --border-color-interactive: ${c.raised} !important;
        --checkbox-border-color: ${c.dim} !important;
        --input-text-background-color: ${c.background} !important;
        --input-text-color: ${c.foreground} !important;
        --input-text-border-color: ${c.raised} !important;

        /* the window behind the tab strip, and the toolbars sitting on it.
           The selected tab takes the toolbar's colour, with neither the
           pressed button's outline nor a shadow, so that it reads as
           continuous with the bar below it, and the separator between the
           toolbars and the page takes it too, so there is no line there. */
        --toolbox-background-color: ${c.background} !important;
        --toolbox-background-color-inactive: ${c.background} !important;
        --toolbox-text-color: ${c.foreground} !important;
        --toolbox-text-color-inactive: ${c.dim} !important;
        --toolbar-background-color: ${c.surface} !important;
        --toolbar-text-color: ${c.foreground} !important;
        --toolbarbutton-icon-fill: ${c.foreground} !important;
        /* a toolbar button or a bookmark under the pointer is a filled block;
           the outline, which GTK otherwise draws in the text colour on hover,
           is what marks the press instead */
        --toolbarbutton-background-color-hover: ${c.raised} !important;
        --toolbarbutton-background-color-active: ${c.raised} !important;
        --toolbarbutton-outline-color-hover: transparent !important;
        --toolbarbutton-outline-color-active: ${c.dim} !important;
        --tab-background-color-selected: ${c.surface} !important;
        --tab-selected-textcolor: ${c.foreground} !important;
        --tab-border-color-selected: transparent !important;
        --tab-box-shadow-selected: none !important;
        --chrome-content-separator-color: ${c.surface} !important;
        /* behind a page that has not painted yet */
        --tabpanel-background-color: ${c.background} !important;

        /* the address bar */
        --toolbar-field-background-color: ${c.background} !important;
        --toolbar-field-background-color-focus: ${c.background} !important;
        --toolbar-field-text-color: ${c.foreground} !important;
        --toolbar-field-text-color-focus: ${c.foreground} !important;
        --toolbar-field-border-color: ${c.surface} !important;
        --toolbar-field-border-color-focus: ${c.accent} !important;
        /* the boxes sitting inside it, such as the search-mode indicator */
        --urlbar-box-background-color: ${c.surface} !important;
        --urlbar-box-background-color-focus: ${c.surface} !important;
        --urlbar-box-background-color-hover: ${c.raised} !important;
        --urlbar-box-text-color: ${c.foreground} !important;

        /* menus and popups. Their border is the same colour as their fill and
           they cast no shadow, so they read as a single block rather than an
           outlined, floating one. */
        --panel-background-color: ${c.surface} !important;
        --panel-text-color: ${c.foreground} !important;
        --panel-border-color: ${c.surface} !important;
        --panel-separator-color: ${c.raised} !important;
        --panel-box-shadow: none !important;

        --sidebar-background-color: ${c.background} !important;
        --sidebar-text-color: ${c.foreground} !important;
      }

      /* Menus and dropdowns name these on themselves, and an element's own
         declaration beats one inherited from :root whatever its origin, so the
         same values have to be said again here. */
      :is(menupopup, panel) {
        --panel-background-color: ${c.surface} !important;
        --panel-text-color: ${c.foreground} !important;
        --panel-border-color: ${c.surface} !important;
        --panel-separator-color: ${c.raised} !important;
        --panel-box-shadow: none !important;
      }

      /* A context menu row takes its hover straight from GTK rather than
         through a token, so it needs a rule rather than a value. */
      :is(menu, menuitem):where([_moz-menuactive]:not([disabled])) {
        background-color: ${c.raised} !important;
        color: ${c.foreground} !important;
      }

      /* Firefox draws checkboxes and radios with its own widget painter, which
         reads `accent-color` for the checked fill and ignores background and
         border entirely — so the unchecked box stayed Firefox's grey whatever
         --checkbox-* said. Turning the widget off is the only way to reach it,
         and that means drawing the mark here too: the tick as an image, the
         radio's dot as a ring shrunk inwards from the edge. */
      :is(.checkbox-check, .radio-check, input[type="checkbox"], input[type="radio"]) {
        appearance: none !important;
        background-color: ${c.background} !important;
        border: none !important;
        background-position: center !important;
        background-repeat: no-repeat !important;
        border-radius: 4px !important;
      }
      :is(.checkbox-check, .radio-check, input[type="checkbox"], input[type="radio"]):hover {
        background-color: ${c.raised} !important;
      }
      :is(.checkbox-check, .radio-check, input[type="checkbox"], input[type="radio"]):active {
        border 1px ${c.dim} !important;
      }
      :is(.radio-check, input[type="radio"]) {
        border-radius: 50% !important;
      }
      :is(
        checkbox[checked] > .checkbox-check,
        radio[selected] > .radio-check,
        input[type="checkbox"]:checked,
        input[type="radio"]:checked
      ) {
        background-color: ${c.accent} !important;
        border-color: ${c.accent} !important;
      }
      :is(radio[selected] > .radio-check, input[type="radio"]:checked) {
        box-shadow: inset 0 0 0 3px ${c.background} !important;
      }
      :is(checkbox[checked] > .checkbox-check, input[type="checkbox"]:checked) {
        background-image: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 16 16'%3E%3Cpath fill='none' stroke='%23${theme.roles.background}' stroke-width='2' d='m3 8.5 3.5 3.5L13 5'/%3E%3C/svg%3E") !important;
      }
    }

    /* A new tab is about:blank, and an empty document paints the default
       canvas rather than anything the chrome sets. The tab a session opens
       with is not about:blank at all: a blank start page is served as
       blanktab.html out of chrome, in the parent process. */
    @-moz-document url("about:blank"),
                   url("about:newtab"),
                   url("about:home"),
                   url("chrome://browser/content/blanktab.html") {
      :root {
        background-color: ${c.background} !important;
      }
    }
  '';

  discordCSS = pkgs.writeText "discord-chrome.css" ''
    @-moz-document url-prefix("chrome://browser/content/browser.xhtml") {
      /* collapsed rather than display: none, which would leave the permission
         and screen sharing prompts with nothing to hang from */
      #navigator-toolbox {
        height: 0 !important;
        min-height: 0 !important;
        overflow: hidden !important;
        border: none !important;
      }
      #sidebar-main {
        display: none !important;
      }
    }
  '';

  lockedPrefs = lib.mapAttrs (
    _: value: {
      Value = value;
      Status = "locked";
    }
  );

  # Sends every page but Discord itself to qutebrowser, whichever way it was
  # opened: a link's page gets a tab, which nothing shows, and Discord's own is
  # always the first.
  discordLinks = ''
    var openElsewhere = {
      observe(channel) {
        channel.QueryInterface(Components.interfaces.nsIHttpChannel);
        if (channel.loadInfo.externalContentPolicyType !== Components.interfaces.nsIContentPolicy.TYPE_DOCUMENT) return;
        var browser = channel.loadInfo.targetBrowsingContext?.embedderElement;
        var window = browser?.ownerDocument.defaultView;
        var tabs = window?.gBrowser;
        var tab = tabs?.getTabForBrowser(browser);
        if (!tab || (channel.URI.host === "discord.com" && tab === tabs.tabs[0])) return;
        channel.cancel(Components.results.NS_BINDING_ABORTED);
        var env = Components.classes["@mozilla.org/file/local;1"].createInstance(Components.interfaces.nsIFile);
        env.initWithPath("${pkgs.coreutils}/bin/env");
        var process = Components.classes["@mozilla.org/process/util;1"].createInstance(Components.interfaces.nsIProcess);
        process.init(env);
        // the libraries are Firefox's
        var command = ["-u", "LD_LIBRARY_PATH", "${lib.getExe apps.qutebrowser}", channel.URI.spec];
        process.runwAsync(command, command.length);
        if (browser.currentURI.spec === "about:blank") window.setTimeout(() => tabs.removeTab(tab), 0);
      },
    };
    Services.obs.addObserver(openElsewhere, "http-on-modify-request");
  '';

  # A Firefox with the theme, `sheets` over its chrome and `script` run at its start.
  themedFirefox =
    {
      sheets,
      script ? "",
      policies,
    }:
    pkgs.wrapFirefox pkgs.firefox-unwrapped {
      extraPolicies = policies;
      # These pick the face for each CSS generic. The missing-glyph *fallback*
      # is not configured here: Firefox picks up fontconfig's fallback chain
      # (the familyFallbacks in nixos/common.nix) through its own
      # -moz-sentinel family resolution, so page content and the sans/serif/mono
      # generics all fall back the same way the rest of the system does. The one
      # place that needed help was chrome UI text, whose font family is the
      # unshipped libadwaita name "Adwaita Sans"; that too is handled in
      # common.nix, by giving that name the same fallback chain.
      extraPrefs = ''
        lockPref("font.name.monospace.x-western", "${theme.fonts.mono.family}");
        lockPref("font.name.sans-serif.x-western", "${theme.fonts.sansSerif.family}");
        lockPref("font.name.serif.x-western", "${theme.fonts.serif.family}");

        // a middle click opens links in tabs and scrolls: without a primary clipboard, as niri has it, it would paste the other one
        lockPref("middlemouse.paste", false);

        // dark chrome, dark about: pages, and dark for the pages that ask
        lockPref("browser.theme.toolbar-theme", 0);
        lockPref("browser.theme.content-theme", 0);
        lockPref("layout.css.prefers-color-scheme.content-override", 0);
        // what a page that names no colours of its own gets
        lockPref("browser.display.background_color", "${c.background}");
        lockPref("browser.display.foreground_color", "${c.foreground}");
        lockPref("browser.anchor_color", "${c.special}");
        lockPref("browser.visited_color", "${c.changed}");
        lockPref("browser.active_color", "${c.accent}");

        // Registering the sheets. nsIStyleSheetService takes a file URI straight
        // out of the store; USER_SHEET is the level userChrome.css itself loads
        // at, so these rules outrank the active theme's. Anything thrown here
        // reaches the user as a "failed to read the configuration file" dialog,
        // hence the catch.
        try {
          var sss = Components.classes["@mozilla.org/content/style-sheet-service;1"]
            .getService(Components.interfaces.nsIStyleSheetService);
          for (var sheet of ${builtins.toJSON (map toString sheets)}) {
            var uri = Components.classes["@mozilla.org/network/io-service;1"]
              .getService(Components.interfaces.nsIIOService)
              .newURI("file://" + sheet);
            if (!sss.sheetRegistered(uri, sss.USER_SHEET)) {
              sss.loadAndRegisterSheet(uri, sss.USER_SHEET);
            }
          }
        } catch (e) {}
      ''
      + script;

      # the autoconfig script above needs Components, which the sandbox it
      # otherwise runs in does not hand out
      extraAutoConfig = ''
        pref("general.config.sandbox_enabled", false);
      '';
    };

  discordFirefox = themedFirefox {
    sheets = [
      chromeCss
      discordCSS
    ];
    script = discordLinks;
    policies = {
      DontCheckDefaultBrowser = true;
      OfferToSaveLogins = false;
      OverrideFirstRunPage = "";
      OverridePostUpdatePage = "";
      SkipTermsOfUse = true;
      Permissions = lib.genAttrs [ "Autoplay" "Camera" "Microphone" "Notifications" ] (_: {
        Allow = [ "https://discord.com" ];
      });
      Preferences = lockedPrefs {
        "browser.download.dir" = userDirs.download;
        "browser.download.folderList" = 2;
        # a link's tab stays behind Discord's until discordLinks closes it
        "browser.link.open_newwindow" = 3;
        "browser.tabs.loadDivertedInBackground" = true;
        "browser.sessionstore.resume_from_crash" = false;
        "browser.translations.automaticallyPopup" = false;
        "general.smoothScroll" = false;
        "media.hardwaremediakeys.enabled" = false;
      };
    };
  };
in
{
  discord = pkgs.symlinkJoin {
    name = "discord";
    paths = [
      (pkgs.writeShellScriptBin "discord" ''
        profile=$HOME/.mozilla/firefox/discord
        mkdir -p "$profile"
        exec ${lib.getExe discordFirefox} --profile "$profile" --name discord --new-window https://discord.com/app
      '')
      (pkgs.makeDesktopItem {
        name = "discord";
        desktopName = "Discord";
        exec = "discord";
        categories = [ "InstantMessaging" ];
        startupWMClass = "discord";
      })
    ];
  };

  firefox = themedFirefox {
    sheets = [ chromeCss ];
    policies = {
      FirefoxSuggest = {
        SponsoredSuggestions = false;
        ImproveSuggest = false;
        Locked = true;
      };
      GenerativeAI = {
        Enabled = false;
      };
      OfferToSaveLogins = false;
      NewTabPage = false;
      DisablePocket = true;
      DisplayBookmarksToolbar = "always";
      ExtensionSettings =
        let
          extension = slug: {
            install_url = "https://addons.mozilla.org/en-US/firefox/downloads/latest/${slug}/latest.xpi";
            installation_mode = "normal_installed";
            private_browsing = true;
          };
        in
        {
          "uBlock0@raymondhill.net" = extension "ublock-origin";
          "{aecec67f-0d10-4fa7-b7c7-609a2db280cf}" = extension "violentmonkey";
          "jid1-fGtBdrROY6E1gA@jetpack" = extension "native-mathml";
          "{d7742d87-e61d-4b78-b8a1-b469842139fa}" = extension "vimium-ff";
        };
      SearchEngines = {
        Add = map (e: {
          Name = e.name;
          URLTemplate = e.url;
          Method = "GET";
          Alias = "@${e.alias}";
        }) searchEngines.all;
        Default = searchEngines.default;
        Remove = [
          "DuckDuckGo"
          "Bing"
          "Google"
          "eBay"
          "Amazon.com"
          "Perplexity"
          "Wikipedia (en)"
        ];
      };
      Preferences = lockedPrefs {
        "browser.aboutConfig.showWarning" = false;
        # folderList 2 = use browser.download.dir. Firefox still resolves the
        # *system* downloads dir on startup (Downloads panel, telemetry) and
        # recreates it if missing; the user-dirs.dirs in nixos/common.nix
        # points that at downloadDir too, so ~/Downloads stops reappearing.
        "browser.download.dir" = userDirs.download;
        "browser.download.folderList" = 2;
        # all links open in current tab except when ctrl-clicking
        "browser.link.open_newwindow" = 1;
        "browser.link.open_newwindow.restriction" = 0;
        # ...except for links in external apps, which open in a new tab in the last-viewed window
        "browser.link.open_newwindow.override.external" = 3;
        "browser.newtab.url" = "about:blank";
        "browser.search.suggest.enabled" = false;
        "browser.startup.homepage" = "about:blank";
        "browser.urlbar.autoFill" = false;
        "browser.urlbar.quicksuggest.enabled" = false;
        "browser.urlbar.shortcuts.actions" = false;
        "browser.urlbar.shortcuts.bookmarks" = false;
        "browser.urlbar.shortcuts.history" = false;
        "browser.urlbar.shortcuts.tabs" = false;
        "browser.urlbar.showSearchTerms.enabled" = false;
        "browser.urlbar.suggest.addons" = false;
        "browser.urlbar.suggest.bookmark" = false;
        "browser.urlbar.suggest.calculator" = true;
        "browser.urlbar.suggest.clipboard" = false;
        "browser.urlbar.suggest.engines" = false;
        "browser.urlbar.suggest.fakespot" = false;
        "browser.urlbar.suggest.history" = false;
        "browser.urlbar.suggest.mdn" = false;
        "browser.urlbar.suggest.openpage" = false;
        "browser.urlbar.suggest.quickactions" = false;
        "browser.urlbar.suggest.recentsearches" = false;
        "browser.urlbar.suggest.remotetab" = false;
        "browser.urlbar.suggest.searches" = false;
        "browser.urlbar.suggest.topsites" = false;
        "browser.urlbar.suggest.trending" = false;
        "browser.urlbar.suggest.weather" = false;
        "browser.urlbar.suggest.yelp" = false;
        "browser.translations.automaticallyPopup" = false;
        "browser.nova.enabled" = false;
        "general.autoScroll" = true;
        "media.hardwaremediakeys.enabled" = false;
        "startup.homepage_welcome_url" = "about:blank";
        "extensions.quarantinedDomains.enabled" = false;
        "full-screen-api.warning.timeout" = 0;
        "media.autoplay.default" = 5;
        "media.autoplay.blocking_policy" = 2;
      };
    };
  };

  qutebrowser = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.qutebrowser.overrideAttrs (old: {
      patches = (old.patches or [ ]) ++ [ ./assets/qutebrowser-find-css-again.patch ];
      # The default background also shows before a page's first frame, so it is dark but under a page that has none of its own.
      postPatch = (old.postPatch or "") + ''
        substituteInPlace qutebrowser/browser/webengine/webview.py --replace-fail \
          "        config.instance.changed.connect(self._set_bg_color)
        " "        config.instance.changed.connect(self._set_bg_color)
                self._set_dark_bg()
                self.urlChanged.connect(lambda _url: self.isLoading() and self._set_dark_bg())
                self.contentsSizeChanged.connect(lambda _size: self.isLoading() and self._light_if_bare())
                self.loadFinished.connect(lambda _ok: self._light_if_bare())
        " --replace-fail \
          "    @config.change_filter('colors.webpage.bg')
        " "    def _set_dark_bg(self):
                self.setBackgroundColor(QColor('${c.background}'))

            def _light_if_bare(self):
                self.runJavaScript(open('${qutebrowserIsBare}').read(), lambda bare: bare and self._set_bg_color())

            @config.change_filter('colors.webpage.bg')
        " --replace-fail "import QPalette" "import QColor, QPalette"
      '';
    });
    # Only the config is pointed at the store; --basedir would also move
    # cookies, history and cache away from the XDG dirs.
    flags."--config-py" = "${pkgs.writeText "qutebrowser-config.py" ''
      import json

      import yaml
      from qutebrowser.browser import greasemonkey, hints

      # Anything set with :set lasts until the next restart, but per-site
      # values are kept: that is where answers to permission prompts go.
      config.load_autoconfig(False)
      try:
          with open(config.configdir / 'autoconfig.yml') as f:
              _autoconfig = yaml.safe_load(f)['settings']
      except FileNotFoundError:
          _autoconfig = {}
      for name, values in _autoconfig.items():
          for pattern, value in values.items():
              if pattern != 'global':
                  config.set(name, value, pattern)

      c.hints.selectors['all'].append('[data-qute-scrollable]')
      c.hints.selectors['all'].append('[onclick]')
      c.qt.args = [
        'enable-unsafe-webgpu',
        'ignore-gpu-blocklist',
        # QtWebEngine 6.140 crashes whole when a page goes while the GPU's decoder of its video is made (CHECK(frame_converter_) in VideoDecoderPipeline's constructor)
        'disable-accelerated-video-decode',
        # the buffers it can't make for the frames of such videos take tiles of the page with them, which are white until they are drawn again
        'disable-gpu-memory-buffer-video-frames',
      ]

      # Google refuses sign-in from qutebrowser's own Firefox UA quirk, but
      # accepts this older one.
      # https://github.com/qutebrowser/qutebrowser/issues/5182
      config.set(
          'content.headers.user_agent',
          'Mozilla/5.0 ({os_info}; rv:135.0) Gecko/20100101 Firefox/135',
          'https://accounts.google.com/*',
      )

      config.unbind('<Shift-Escape>', mode='passthrough')
      config.bind('<Control-Shift-Tab>', 'mode-leave', mode='passthrough')
      # :scroll sends arrow keys, which move whatever element has focus;
      # :scroll-px only ever moves the window
      config.bind("k", "scroll up")
      config.bind("j", "scroll down")
      config.bind("h", "scroll left")
      config.bind("l", "scroll right")
      config.bind(",", "cmd-set-text :")
      config.bind("<Ctrl+j>", "tab-next")
      config.bind("<Ctrl+k>", "tab-prev")
      config.unbind("J")
      config.unbind("K")
      config.unbind(":")
      # jseval swallows a trailing ;; unless it's not the first command
      config.bind("f", "nop ;; jseval --quiet --file ${qutebrowserTagScrollable} ;; hint")

      with open("${pkgs.writeText "qutebrowser-settings.json" (builtins.toJSON qutebrowserSettings)}") as f:
          for name, value in json.load(f).items():
              config.set(name, value)

      # Hint labels are all styled by one application-wide stylesheet, so
      # telling scrollable elements apart means reaching into qutebrowser's
      # internals. That, like the patches below it, goes last because an
      # exception ends config.py there.
      _hint_label_init = hints.HintLabel.__init__

      def _hint_label_init_scrollable(self, elem, context):
          _hint_label_init(self, elem, context)
          if 'data-qute-scrollable' in elem:
              self.setStyleSheet(
                  'background-color: ${c.secondaryAccent};'
                  ' border-color: ${c.secondaryAccent};'
              )

      hints.HintLabel.__init__ = _hint_label_init_scrollable

      # qutebrowser reads userscripts only from its XDG data and config dirs
      _scripts_dirs = greasemonkey._scripts_dirs
      greasemonkey._scripts_dirs = lambda: _scripts_dirs() + ['${qutebrowserUserscripts}', '${qutebrowserNoMiddlePaste}', '${qutebrowserNoAutoplay}']
    ''}";
  };
}
