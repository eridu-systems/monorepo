# The animated shader of the wallpaper and lock screen, and the locker that shows it.
{
  pkgs,
  wrappers,
  apps,
  theme,
  color,
  ...
}:
let
  # shaderbg has no way to give a shader a texture, so a caption has to be
  # compiled into the shader as geometry: this shapes the string in the theme's
  # mono face and emits its glyph outlines as GLSL line segments.
  textToGlsl = pkgs.writeText "text-to-glsl.py" ''
    """Turn a short string into GLSL glyph geometry.

    shaderbg has no way to hand a shader a texture, so the only way to get real
    type onto the wallpaper is to compile the outlines into the shader itself.
    This shapes the text with HarfBuzz (so kerning is the font's own), flattens
    the glyph outlines to line segments, and prints them as a GLSL constant array
    in em units with the baseline at y = 0. checker-drift.frag turns that back
    into an antialiased signed distance field.

        text-to-glsl.py <font-file> <text>
    """

    import math
    import sys

    import uharfbuzz as hb
    from fontTools.pens.basePen import BasePen
    from fontTools.ttLib import TTFont

    # Subdivision knob, in em. Not a strict bound — it feeds the heuristic in
    # _curveToOne, which in practice overshoots it by about 2x — but at this value
    # the flattened outline stays within 1.75 milli-em of the true curve, which is
    # 0.25 px for a caption an eighth of a 1200p screen tall. At 0.002 it was half
    # a pixel, enough to make the curves visibly faceted. The segment count (796
    # for "lock screen") sets both the shader's compile time and its per-pixel
    # cost, and swaylock-plugin gives up on the wallpaper program if it has not
    # drawn within 4 s of starting, which a slow resume can eat: 0.0002 gave 1575
    # segments, 1.1 s to compile cold on adze's GPU and 43 ms per 2880x1800 frame.
    TOLERANCE = 0.001

    # Added to every advance, in em. A mono face is spaced for text sizes, and
    # at caption size that reads as loose.
    TRACKING = -0.05


    def _bezier3(p0, p1, p2, p3, t):
        u = 1.0 - t
        a, b, c, d = u * u * u, 3 * u * u * t, 3 * u * t * t, t * t * t
        return (
            a * p0[0] + b * p1[0] + c * p2[0] + d * p3[0],
            a * p0[1] + b * p1[1] + c * p2[1] + d * p3[1],
        )


    class FlattenPen(BasePen):
        """Collects closed contours as lists of points, curves subdivided."""

        def __init__(self, glyph_set, upem):
            super().__init__(glyph_set)
            self.upem = upem
            self.contours = []
            self._current = None

        def _moveTo(self, pt):
            self._current = [pt]

        def _lineTo(self, pt):
            self._current.append(pt)

        def _curveToOne(self, p1, p2, p3):
            # BasePen turns quadratics into cubics for us, so this is the only
            # curve case to handle.
            p0 = self._current[-1]
            length = sum(
                math.dist(a, b) for a, b in zip((p0, p1, p2), (p1, p2, p3))
            ) / self.upem
            # A cubic's deviation from n chords falls off as 1/n^2.
            steps = min(24, max(2, math.ceil(math.sqrt(length / (8 * TOLERANCE)))))
            for i in range(1, steps + 1):
                self._current.append(_bezier3(p0, p1, p2, p3, i / steps))

        def _closePath(self):
            if self._current and len(self._current) > 2:
                self.contours.append(self._current)
            self._current = None

        def _endPath(self):
            self._closePath()


    def shape(font_path, text):
        """Yield (glyph_id, x_offset, y_offset) in font units, plus the em size."""
        face = hb.Face(hb.Blob.from_file_path(font_path))
        font = hb.Font(face)
        font.scale = (face.upem, face.upem)
        hb.ot_font_set_funcs(font)

        buf = hb.Buffer()
        buf.add_str(text)
        buf.guess_segment_properties()
        hb.shape(font, buf)

        pen_x = pen_y = 0
        placed = []
        for info, pos in zip(buf.glyph_infos, buf.glyph_positions):
            placed.append((info.codepoint, pen_x + pos.x_offset, pen_y + pos.y_offset))
            pen_x += pos.x_advance + (round(TRACKING * face.upem) if pos.x_advance else 0)
            pen_y += pos.y_advance
        return placed, face.upem


    def segments(font_path, text):
        placed, upem = shape(font_path, text)
        tt = TTFont(font_path)
        order = tt.getGlyphOrder()
        glyph_set = tt.getGlyphSet()

        out = []
        for gid, dx, dy in placed:
            pen = FlattenPen(glyph_set, upem)
            glyph_set[order[gid]].draw(pen)
            for contour in pen.contours:
                pts = [((x + dx) / upem, (y + dy) / upem) for x, y in contour]
                # Close the contour: the sign of the distance field comes from a
                # crossing count, which needs every contour to be a closed loop.
                for a, b in zip(pts, pts[1:] + pts[:1]):
                    if a != b:
                        out.append((a, b))
        return out


    def main():
        font_path, text = sys.argv[1], sys.argv[2]
        segs = segments(font_path, text)
        xs = [p[0] for seg in segs for p in seg]
        ys = [p[1] for seg in segs for p in seg]

        print(f'// "{text}" — {len(segs)} segments, em units, baseline at y = 0.')
        print(f"#define LABEL_SEG_COUNT {len(segs)}")
        print(f"const vec2 LABEL_MIN = vec2({min(xs):.4f}, {min(ys):.4f});")
        print(f"const vec2 LABEL_MAX = vec2({max(xs):.4f}, {max(ys):.4f});")
        print("const vec4 LABEL_SEG[LABEL_SEG_COUNT] = vec4[LABEL_SEG_COUNT](")
        body = [
            f"    vec4({a[0]:.4f}, {a[1]:.4f}, {b[0]:.4f}, {b[1]:.4f})" for a, b in segs
        ]
        print(",\n".join(body))
        print(");")


    if __name__ == "__main__":
        main()
  '';

  labelGeometry =
    text:
    pkgs.runCommand "label-geometry.glsl"
      {
        nativeBuildInputs = [
          (pkgs.python3.withPackages (ps: [
            ps.fonttools
            ps.uharfbuzz
          ]))
        ];
      }
      ''
        python3 ${textToGlsl} ${theme.fonts.mono.file} ${pkgs.lib.escapeShellArg text} > $out
      '';

  # Renders the shader below as a wlr-layer-shell wallpaper. Everything but
  # OFFSET is baked in here; OFFSET has to be stamped in at launch (shaderbg's
  # iTime always starts at zero), so the script writes the finished shader into
  # XDG_RUNTIME_DIR first. The name is fixed rather than mktemp'd so relaunches
  # overwrite instead of piling up.
  shaderWallpaper =
    {
      name,
      label ? null,
    }:
    let
      template = pkgs.writeText "${name}.frag" ''
        // checker-drift.frag
        // A checkerboard that slowly warps over the course of hours.
        // Shadertoy-style interface: works with shaderbg, glpaper, and shadertoy.com.
        //
        // Generated from apps/desktop/lock.nix, which interpolates the theme colours
        // and (for the lock screen) the caption. OFFSET is the one value left as a
        // placeholder, because it is stamped in at launch time (see below).

        // ---------------------------------------------------------------- tunables --
        #define HOUR      3600.0
        #define CYCLE     (6 * HOUR)    // period of the slowest warp component
        #define SQUARES   12.0          // checker squares across the screen height
        #define WARP      0.55          // distortion strength (0 = flat checkerboard)

        // Seconds added to iTime. shaderbg's iTime always starts at zero, so without
        // this every launch would show the same frame; the launcher substitutes the
        // seconds elapsed since UTC midnight, which ties the pattern to the wall clock
        // and makes it start somewhere different on every boot. It is reduced modulo a
        // day (a whole number of CYCLEs) because iTime is a 32-bit float, and a raw
        // Unix epoch would quantise to ~128-second steps.
        #define OFFSET    @OFFSET@.0

        // 1 on the lock screen, 0 on the desktop background.
        #define LABEL      ${if label == null then "0" else "1"}
        #define LABEL_SIZE 0.1          // caption em size, as a fraction of screen height

        const vec3 COL_A = ${color.glsl theme.roles.background};
        const vec3 COL_B = ${color.glsl theme.roles.surface};
        const vec3 COL_LABEL = ${color.glsl theme.roles.foreground};

        #define TAU 6.28318530718

        mat2 rot(float a) { float c = cos(a), s = sin(a); return mat2(c, -s, s, c); }

        // Analytically box-filtered checkerboard (iq). Without this you get vicious
        // moire wherever the warp compresses the grid below one pixel per square.
        float checker(vec2 p) {
            vec2 w = fwidth(p) + 0.001;
            vec2 i = 2.0 * (abs(fract((p - 0.5 * w) * 0.5) - 0.5)
                          - abs(fract((p + 0.5 * w) * 0.5) - 0.5)) / w;
            return 0.5 - 0.5 * i.x * i.y;
        }

        // Three octaves of sinusoidal domain warping. t is fraction of CYCLE, so an
        // integer time-multiplier is an integer number of full turns per CYCLE and
        // therefore seamless across the CYCLE boundary; the eight multipliers here
        // (across warp, rot and the breathing below) are pairwise coprime-ish (1-8,
        // skipping nothing that would share a factor with all the rest) so the
        // combined pattern doesn't visibly repeat before the full CYCLE is up.
        vec2 warp(vec2 p, float t) {
            p += WARP * 1.00 * vec2(sin(1.1 * p.y + TAU * t * 4.0),
                                    cos(1.3 * p.x + TAU * t * 3.0));
            p += WARP * 0.45 * vec2(sin(2.7 * p.y - TAU * t * 6.0),
                                    cos(2.3 * p.x + TAU * t * 5.0));
            p += WARP * 0.18 * vec2(sin(5.1 * p.y + TAU * t * 8.0),
                                    cos(4.7 * p.x - TAU * t * 7.0));
            return p;
        }

        #if LABEL
        // ------------------------------------------------------------------ label --
        // shaderbg cannot hand a shader a texture, so the caption is compiled in as
        // geometry: the glyph outlines of theme.fonts.mono, shaped and flattened
        // to line segments by the python in lock.nix at build time.
        ${if label == null then "" else builtins.readFile (labelGeometry label)}

        // Signed distance to those outlines, negative inside (iq's polygon SDF, one
        // segment at a time). The sign is a crossing count, which is what makes the
        // counters in 'o' and 'e' come out hollow.
        float labelSDF(vec2 p) {
            float d = 1e9;
            float s = 1.0;
            for (int i = 0; i < LABEL_SEG_COUNT; i++) {
                vec2 a = LABEL_SEG[i].xy;
                vec2 b = LABEL_SEG[i].zw;
                vec2 e = b - a;
                vec2 w = p - a;
                vec2 q = w - e * clamp(dot(w, e) / dot(e, e), 0.0, 1.0);
                d = min(d, dot(q, q));
                bvec3 c = bvec3(p.y >= a.y, p.y < b.y, e.x * w.y > e.y * w.x);
                if (all(c) || all(not(c))) s = -s;
            }
            return s * sqrt(d);
        }

        // Antialiased coverage of the caption, centred on its own bounding box. The
        // bounding-box test keeps the segment loop off all but a few thousand pixels.
        float label(vec2 fragCoord) {
            float em = LABEL_SIZE * iResolution.y;
            vec2 p = (fragCoord - 0.5 * iResolution.xy) / em
                   + 0.5 * (LABEL_MIN + LABEL_MAX);

            if (any(lessThan(p, LABEL_MIN - 0.02)) || any(greaterThan(p, LABEL_MAX + 0.02))) {
                return 0.0;
            }
            return clamp(0.5 - labelSDF(p) * em, 0.0, 1.0);
        }
        #endif

        void mainImage(out vec4 fragColor, in vec2 fragCoord) {
            float t = (iTime + OFFSET) / CYCLE;

            // Aspect-correct coords, centred, 1 unit = screen height.
            vec2 uv = (fragCoord - 0.5 * iResolution.xy) / iResolution.y;

            uv *= rot(0.25 * sin(TAU * t * 1.0));    // slow tilt
            uv *= 1.0 + 0.15 * sin(TAU * t * 2.0);   // slow breathing

            float c = checker(warp(uv, t) * SQUARES);
            vec3 col = mix(COL_A, COL_B, c);

            // Ordered-ish dither: kills banding on 8-bit displays.
            col += (fract(sin(dot(fragCoord, vec2(12.9898, 78.233))) * 43758.5453) - 0.5) / 255.0;

        #if LABEL
            col = mix(col, COL_LABEL, label(fragCoord));
        #endif

            fragColor = vec4(col, 1.0);
        }
      '';
    in
    pkgs.writeShellApplication {
      inherit name;
      runtimeInputs = [
        pkgs.coreutils
        pkgs.gnused
        pkgs.shaderbg
      ];
      text = ''
        # one file per output, since swaylock-plugin's --command-each runs an
        # instance per output and they would otherwise clobber each other
        shader="''${XDG_RUNTIME_DIR:-/tmp}/${name}''${SWAYLOCK_PLUGIN_OUTPUT_NAME:+.''${SWAYLOCK_PLUGIN_OUTPUT_NAME}}.frag"
        sed "s/@OFFSET@/$(( $(date +%s) % 86400 ))/" ${template} > "$shader"
        exec shaderbg --fps 10 '*' "$shader"
      '';
    };
in
{
  inherit (pkgs) shaderbg;

  shaderbg-wallpaper = shaderWallpaper { name = "shaderbg-wallpaper"; };
  shaderbg-lock = shaderWallpaper {
    name = "shaderbg-lock";
    label = "lock screen";
  };

  # swaylock-plugin is a swaylock fork that draws its background with a
  # wlr-layer-shell wallpaper program instead of a static image, which is the
  # only way to get the animated shader onto the lock screen. Its PAM service is
  # named after the binary, so common.nix configures "swaylock-plugin".
  swaylock-plugin = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.swaylock-plugin;
    flags = {
      "-F" = true;
      "-u" = true;
      # --command-each, not --command: an output that disappears and comes back
      # (lid close/open) gets a fresh instance, where a single instance would
      # have to survive its surface going away. swaylock's fallback to a flat
      # fill is permanent once taken.
      "--command-each" = "${apps.shaderbg-lock}/bin/shaderbg-lock";
    };
  };
}
