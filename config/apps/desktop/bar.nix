# The status bar, i3bar-river, and the program that writes its blocks.
{
  pkgs,
  wrappers,
  apps,
  theme,
  color,
  ...
}:
let
  c = color.hashAll theme.roles;
  font = "${theme.fonts.mono.family} ${toString theme.fonts.mono.size}";

  # Status generator for i3bar-river: prints the whole bar as one i3bar-protocol
  # JSON array whenever any part of it changes.
  #
  # Every section is a Section: a function that returns its block, the period it
  # is polled on, and optionally the topic whose watcher thread can make it poll
  # sooner. Sections are polled independently, so cpu measures over its own five
  # seconds however often the volume or the song changes, and a keypress moves
  # only the block it concerns. Rendering is still one pass over the cached
  # blocks, so there is no second copy of the bar to keep in sync.
  #
  # Periods are counted from the epoch rather than from the last poll, which is
  # what puts the clock's tick on the second.
  #
  # The i3bar protocol has a single, right-aligned list of blocks, so everything
  # lives on the right; spacing between blocks is baked into the strings rather
  # than left to separator_block_width. Blocks are pango markup so a block can
  # mix the default foreground with the accent colour.
  status = pkgs.writeText "bar-status.py" ''
    import functools
    import html
    import json
    import re
    import subprocess
    import sys
    import threading
    import time
    from datetime import datetime

    ACCENT = "${c.status}"
    BATTERY = "/sys/class/power_supply/BAT0"


    CONTROL = re.compile("[\x00-\x08\x0b-\x1f\x7f]")


    def plain(text):
        return html.escape(CONTROL.sub("", text))


    def hi(text):
        return f'<span foreground="{ACCENT}">{plain(text)}</span>'


    def block(markup):
        return {
            "full_text": markup,
            "markup": "pango",
            "separator": False,
            "separator_block_width": 0,
        }


    def truncate(text, limit):
        return text if len(text) <= limit else text[: limit - 1] + "…"


    def run(*argv):
        """Command output, or None if the command is unhappy. Nothing here is
        essential enough to be worth dying over."""
        try:
            out = subprocess.run(
                argv, capture_output=True, text=True, errors="replace", timeout=2
            )
        except (OSError, subprocess.TimeoutExpired):
            return None
        return out.stdout if out.returncode == 0 else None


    def read(path, default=None):
        try:
            with open(path, errors="replace") as f:
                return f.read().strip()
        except OSError:
            return default


    def read_line(path):
        with open(path) as f:
            return f.readline()


    def audio():
        # wpctl's scale is the cubic one the volume keybindings use
        out = run("wpctl", "get-volume", "@DEFAULT_AUDIO_SINK@")
        if out is None or not out.startswith("Volume:"):
            return None
        volume = round(float(out.split()[1]) * 100)
        return block(plain("audio ") + hi(f"{volume}%") + plain("  "))


    def mpv():
        fmt = "\x1f".join(
            "{{%s}}" % f
            for f in ("status", "artist", "album", "title", "duration(position)")
        )
        out = run("playerctl", "-p", "mpv", "metadata", "-f",
                  fmt + "/{{duration(mpris:length)}}")
        if out is None:
            return None
        status, artist, album, title, elapsed = out.strip("\n").split("\x1f")
        if status not in ("Playing", "Paused"):
            return None
        arrow = "→" if status == "Playing" else "*"
        return block(
            plain("mpv ")
            + hi(
                f"{truncate(artist, 15)}:{truncate(album, 20)}"
                f":{truncate(title, 20)} {arrow}{elapsed}"
            )
            + plain("  ")
        )


    CPU = {}


    def cpu():
        """Busy fraction since the previous call, so the window is the section's
        own period however often the rest of the bar redraws."""
        fields = [int(x) for x in read_line("/proc/stat").split()[1:]]
        busy, total = sum(fields) - fields[3] - fields[4], sum(fields)
        was = CPU.get("sample")
        CPU["sample"] = (busy, total)
        if was is None or total == was[1]:
            return None
        percent = round((busy - was[0]) / (total - was[1]) * 100)
        return block(plain("cpu ") + hi(f"{percent}%") + plain("  "))


    def memory():
        values = {}
        for line in read("/proc/meminfo", "").splitlines():
            key, _, value = line.partition(":")
            values[key] = int(value.split()[0])
        if not values.get("MemTotal"):
            return None
        used = 100 * (values["MemTotal"] - values["MemAvailable"]) / values["MemTotal"]
        return block(plain("mem ") + hi(f"{round(used)}%") + plain("  "))


    def battery():
        state = read(f"{BATTERY}/status")
        if state is None or state == "Unknown":
            return None
        icon = {"Charging": "↑", "Discharging": "↓"}.get(state, "*")
        text = icon + read(f"{BATTERY}/capacity", "?") + "%"
        # energy_* on some batteries, charge_* on others; either pair divides out
        # to hours. power_now is 0 on a full battery, and while it settles after a
        # state change.
        for now, rate in (("energy", "power"), ("charge", "current")):
            level = read(f"{BATTERY}/{now}_now")
            speed = read(f"{BATTERY}/{rate}_now")
            if level is None or speed is None or int(speed) == 0:
                continue
            if state == "Charging":
                full = int(read(f"{BATTERY}/{now}_full", level))
                level = str(full - int(level))
            minutes = round(int(level) / int(speed) * 60)
            text += " %d:%02d" % (minutes // 60, minutes % 60)
            break
        return block(plain("battery ") + hi(text) + plain("  "))


    def clock():
        now = datetime.now().astimezone()
        offset = now.strftime("%z")
        return block(plain(now.strftime("%Y-%m-%dT%H:%M:%S") + offset[:3] + ":" + offset[3:]))


    class Section:
        """One part of the bar: what to poll, how often, and which watcher topic
        makes it poll early. `due` is on a multiple of `period` from the epoch, so
        a section's rhythm does not shift when something else wakes the loop."""

        def __init__(self, poll, period, topic=None):
            self.poll = poll
            self.period = period
            self.topic = topic
            self.due = 0.0
            self.markup = None

        def refresh(self, now):
            self.due = (now // self.period + 1) * self.period
            try:
                self.markup = self.poll()
            except Exception as error:
                self.markup = block(hi(f"{self.poll.__name__}: {error}") + plain("  "))


    def watch(argv, match, topic, fired, wake):
        """Add `topic` to `fired` for every line of `argv`'s output containing
        `match`, and wake the main loop. Both of the commands used here are
        long-lived streams that print nothing until the thing they watch changes,
        so this costs nothing while idle."""
        while True:
            try:
                with subprocess.Popen(
                    argv,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.DEVNULL,
                    text=True,
                    errors="replace",
                ) as proc:
                    for line in proc.stdout:
                        if match in line:
                            fired.add(topic)
                            wake.set()
            except OSError:
                return
            except Exception:
                pass
            # the stream ended (pipewire restarted, say); don't spin on it
            time.sleep(5)


    def main():
        sections = [
            Section(audio, 10, "audio"),
            # a second, for the elapsed-time counter
            Section(mpv, 1, "mpv"),
            Section(cpu, 5),
            Section(memory, 5),
            Section(battery, 30),
            Section(clock, 1),
        ]

        fired = set()
        wake = threading.Event()
        for argv, match, topic in (
            # playerctl --follow prints only when its *formatted* output changes,
            # so the format has to name everything the block reacts to: status
            # alone would follow a pause but not a change of song.
            (
                ("playerctl", "-p", "mpv", "--follow", "metadata",
                 "-f", "{{status}} {{artist}} {{album}} {{title}}"),
                "",
                "mpv",
            ),
            (("pactl", "subscribe"), "on sink #", "audio"),
        ):
            threading.Thread(
                target=watch, args=(argv, match, topic, fired, wake), daemon=True
            ).start()

        if "--resume" not in sys.argv:
            print(json.dumps({"version": 1}), flush=True)
            print("[", flush=True)
        while True:
            wake.clear()
            now = time.time()
            for section in sections:
                if now >= section.due or section.topic in fired:
                    fired.discard(section.topic)
                    section.refresh(now)
            print(json.dumps([s.markup for s in sections if s.markup]) + ",", flush=True)
            if wake.wait(max(min(s.due for s in sections) - time.time(), 0)):
                # coalesce the burst a drag of the volume slider produces
                time.sleep(0.05)


    if __name__ == "__main__":
        try:
            main()
        except BrokenPipeError:
            sys.stdout = None
            sys.exit(0)
  '';
in
{
  # The bar's content, as i3bar-protocol JSON. It is a wrapper rather than a
  # bare script so that the tools it shells out to are on its PATH: i3bar-river
  # starts it with `sh -c`, inheriting whatever PATH niri had.
  bar-status = pkgs.writeShellApplication {
    name = "bar-status";
    runtimeInputs = [
      pkgs.python3
      apps.playerctl
      pkgs.wireplumber
      # for `pactl subscribe`, which is what makes a volume change show up
      # immediately rather than at the next tick
      pkgs.pulseaudio
    ];
    # i3bar-river never restarts its status command and reads the protocol
    # header once, so a restart continues the stream (--resume) instead of
    # starting a new one. Exit 0 means the reader went away.
    text = ''
      while :; do
        python3 ${status} "$@" && exit 0
        set -- --resume
        sleep 1
      done
    '';
  };

  # one process for every output
  i3bar-river = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.i3bar-river;
    flags."--config" =
      pkgs.runCommand "i3bar-river.toml"
        {
          # i3bar-river centres each block's text vertically, so a bar exactly one
          # line of the font tall has no padding above or below it. The height
          # has to be a whole number of logical pixels, and the line's is measured
          # with pango just as i3bar-river measures its blocks.
          nativeBuildInputs = [
            (pkgs.python3.withPackages (p: [ p.pygobject3 ]))
            pkgs.gobject-introspection
          ];
          buildInputs = [ pkgs.pango ];
          FONTCONFIG_FILE = pkgs.makeFontsConf { fontDirectories = [ theme.fonts.mono.package ]; };
          measure = ''
            import gi
            gi.require_version("Pango", "1.0")
            gi.require_version("PangoCairo", "1.0")
            from gi.repository import Pango, PangoCairo
            layout = Pango.Layout.new(PangoCairo.FontMap.get_default().create_context())
            layout.set_font_description(Pango.FontDescription.from_string("${font}"))
            print(layout.get_pixel_size().height)
          '';
          config = ''
            command = "${apps.bar-status}/bin/bar-status"

            # fully transparent; the blur comes from niri's layer-rule
            background = "${c.surface}00"
            color = "${c.foreground}ff"

            font = "${font}"
            separator_width = 0.0

            position = "top"
            # top layer, not the default bottom: niri zooms background and bottom
            # layer surfaces along with the workspaces in the overview, while top
            # and overlay stay put on screen
            layer = "top"

            # niri's workspaces are already in the overview; the bar is only the
            # status line
            show_tags = false
            show_layout_name = false
            show_mode = false
          '';
          passAsFile = [
            "measure"
            "config"
          ];
        }
        ''
          export HOME=$TMPDIR
          { cat $configPath; echo "height = $(python3 $measurePath)"; } > $out
        '';
  };
}
