# Claude Code, wrapped with its settings, instructions, status line and notification hooks.
{
  pkgs,
  wrappers,
  private,
  theme,
  color,
  ...
}:
let
  instructions = private.instructions;

  # the gauges are green/yellow/red because that is what a gauge is, so this
  # names palette colours rather than roles
  statusLine = pkgs.writeShellApplication {
    name = "claude-statusline";
    runtimeInputs = [
      pkgs.jq
      pkgs.git
      pkgs.coreutils
    ];
    text = ''
      set -uo pipefail

      input=$(cat)
      get() { printf '%s' "$input" | jq -r "$1 // empty"; }

      GREEN=$'${color.ansiFg theme.colors.green}'
      RED=$'${color.ansiFg theme.colors.red}'
      YELLOW=$'${color.ansiFg theme.colors.yellow}'
      RESET=$'${color.ansiReset}'

      pct_color() {
        local pct=$1
        if [ "$pct" -ge 80 ]; then
          printf '%s' "$RED"
        elif [ "$pct" -ge 50 ]; then
          printf '%s' "$YELLOW"
        else
          printf '%s' "$GREEN"
        fi
      }

      repeat() {
        local char=$1 count=$2 s
        printf -v s '%*s' "$count" '''
        printf '%s' "''${s// /$char}"
      }

      # "resets_at" is unix epoch seconds; render a compact countdown
      reltime() {
        local target=$1 left
        left=$(( target - $(date +%s) ))
        if [ "$left" -le 0 ]; then
          printf 'now'
        elif [ "$left" -lt 3600 ]; then
          printf '%dm' "$(( left / 60 ))"
        elif [ "$left" -lt 86400 ]; then
          printf '%dh%02dm' "$(( left / 3600 ))" "$(( left % 3600 / 60 ))"
        else
          printf '%dd%02dh' "$(( left / 86400 ))" "$(( left % 86400 / 3600 ))"
        fi
      }

      bar() {
        local pct=$1 width=10 filled empty
        filled=$(( (pct * width + 50) / 100 ))
        if [ "$filled" -gt "$width" ]; then filled=$width; fi
        if [ "$filled" -lt 0 ]; then filled=0; fi
        empty=$((width - filled))
        printf '%s%s' "$(repeat '█' "$filled")" "$(repeat '░' "$empty")"
      }

      model=$(get '.model.display_name')
      effort=$(get '.effort.level')
      cwd=$(get '.workspace.current_dir')
      repo=$(printf '%s' "$input" | jq -r '.workspace.repo | if . then .owner + "/" + .name else empty end')

      branch=""
      added=0
      removed=0
      if [ -n "$cwd" ] && git -C "$cwd" --no-optional-locks rev-parse --is-inside-work-tree >/dev/null 2>&1; then
        branch=$(git -C "$cwd" --no-optional-locks branch --show-current 2>/dev/null)
        if [ -z "$repo" ]; then
          toplevel=$(git -C "$cwd" --no-optional-locks rev-parse --show-toplevel 2>/dev/null)
          repo=$(basename "$toplevel")
        fi
        while IFS=$'\t' read -r a d _; do
          [ "$a" = "-" ] && continue
          added=$((added + a))
          removed=$((removed + d))
        done < <(git -C "$cwd" --no-optional-locks diff HEAD --numstat 2>/dev/null)
      fi

      result=""
      add_part() {
        local p="$1"
        if [ -z "$p" ]; then
          return
        fi
        if [ -n "$result" ]; then
          result="''${result}  ''${p}"
        else
          result="''${p}"
        fi
      }

      repo_part=""
      if [ -n "$repo" ]; then
        repo_part="''${repo}''${branch:+ (''${branch})}"
      fi
      add_part "$repo_part"

      model_part="''${model}''${effort:+ (''${effort})}"
      add_part "$model_part"

      ctx_pct=$(get '.context_window.used_percentage')
      if [ -n "$ctx_pct" ]; then
        ctx_round=$(printf '%.0f' "$ctx_pct")
        add_part "ctx $(pct_color "$ctx_round")''${ctx_round}% $(bar "$ctx_round")''${RESET}"
      fi

      five_pct=$(get '.rate_limits.five_hour.used_percentage')
      if [ -n "$five_pct" ]; then
        five_round=$(printf '%.0f' "$five_pct")
        five_reset=$(get '.rate_limits.five_hour.resets_at')
        add_part "5h $(pct_color "$five_round")''${five_round}% $(bar "$five_round")''${RESET}''${five_reset:+ $(reltime "$five_reset")}"
      fi

      week_pct=$(get '.rate_limits.seven_day.used_percentage')
      if [ -n "$week_pct" ]; then
        week_round=$(printf '%.0f' "$week_pct")
        week_reset=$(get '.rate_limits.seven_day.resets_at')
        add_part "7d $(pct_color "$week_round")''${week_round}% $(bar "$week_round")''${RESET}''${week_reset:+ $(reltime "$week_reset")}"
      fi

      if [ "$added" -gt 0 ] || [ "$removed" -gt 0 ]; then
        add_part "''${GREEN}+''${added}''${RESET}/''${RED}-''${removed}''${RESET}"
      fi

      printf '%s\n' "$result"
    '';
  };

  # the terminal is not assumed to forward notifications, so Claude Code's own
  # channel finds nothing to write to; the hook runs whatever the channel.
  # The body is pango markup to the daemon, the summary is not.
  claudeNotify = pkgs.writeShellApplication {
    name = "claude-notify";
    runtimeInputs = [
      pkgs.jq
      pkgs.libnotify
      pkgs.coreutils
    ];
    text = ''
      input=$(cat)
      project=$(basename "$(jq -r .cwd <<<"$input")")
      message=$(jq -r '.message // .last_assistant_message // "" | @html' <<<"$input")
      notify-send --app-name="Claude Code" -- "$project" "$message"
    '';
  };

  claudeNotifyHook = {
    type = "command";
    command = "${claudeNotify}/bin/claude-notify";
  };

  claudeSettings = (pkgs.formats.json { }).generate "claude-settings.json" {
    agentPushNotifEnabled = true;
    alwaysThinkingEnabled = true;
    autoCompactEnabled = false;
    idleCompaction = false;
    autoContinueAtUsageLimit = false;
    autoMemoryEnabled = true;
    awaySummaryEnabled = false;
    editorMode = "vim";
    hooks = {
      # idle_prompt repeats, a minute later, what Stop has already said
      Notification = [
        {
          matcher = "^(?!idle_prompt$)";
          hooks = [ claudeNotifyHook ];
        }
      ];
      Stop = [ { hooks = [ claudeNotifyHook ]; } ];
    };
    attribution = {
      sessionUrl = false;
    };
    inputNeededNotifEnabled = true;
    model = "claude-opus-5-6";
    modelSettings."claude-opus-5-6".effortLevel = "high";
    permissions.defaultMode = "auto";
    promptSuggestionEnabled = false;
    showThinkingSummaries = true;
    spinnerTipsEnabled = false;
    statusLine = {
      type = "command";
      command = "${statusLine}/bin/claude-statusline";
    };
    cleanupPeriodDays = 99999;
    theme = "dark";
    tui = "fullscreen";
  };
in
{
  claude-code = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.claude-code;
    runtimeInputs = [
      pkgs.coreutils
    ];
    env."CLAUDE_CONFIG_DIR" = "$HOME/.claude";
    env."CLAUDE_CODE_DISABLE_FEEDBACK_SURVEY" = "1";
    # The instructions file is fully declarative, so a store symlink is fine,
    # but claude-code writes runtime choices (the model and effort picked
    # in-session) back into settings.json, which fails on a symlink into the
    # read-only store. Each launch copies in a fresh writeable version: the
    # declaration stays authoritative, and in-session changes work but don't
    # persist.
    preHook = ''
      mkdir -p "$CLAUDE_CONFIG_DIR"
      install -m600 ${claudeSettings} "$CLAUDE_CONFIG_DIR/settings.json"
      ln -sfn ${instructions} "$CLAUDE_CONFIG_DIR/CLAUDE.md"
    '';
  };
}
