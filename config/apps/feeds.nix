# `feeds` lists the newest entries of the operator's RSS and Atom feeds in a pager.
{
  pkgs,
  lib,
  private,
  ...
}:

{
  feeds = pkgs.writeShellApplication {
    name = "feeds";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.curl
      pkgs.yq
      pkgs.less
    ];
    text = ''
      feeds=(${lib.escapeShellArgs private.feeds})

      tmp=$(mktemp -d)
      trap 'rm -rf "$tmp"' EXIT

      for i in "''${!feeds[@]}"; do
        curl -fsSL --max-time 20 -o "$tmp/$i" "''${feeds[$i]}" ||
          echo "feeds: couldn't fetch ''${feeds[$i]}" >&2 &
      done
      wait

      # RSS 2.0, RSS 1.0 and Atom, as date/channel/link/title separated by
      # \x1f: a non-whitespace separator, so `read` keeps empty fields
      # $channel is jq's, not the shell's
      # shellcheck disable=SC2016
      filter='
        def text: if type == "object" then ."#text" else . end // "";
        (.rss.channel.title // ."rdf:RDF".channel.title // .feed.title | text) as $channel
        | (.rss.channel.item // ."rdf:RDF".item // .feed.entry // [])
        | if type == "array" then .[] else . end
        | [ (.pubDate // .published // .updated // ."dc:date" | text),
            $channel,
            (.link | if type == "array"
                     then map(select((."@rel" // "alternate") == "alternate"))[0]
                     else . end
                   | if type == "object" then ."@href" else . end // ""),
            (.title | text) ]
        | map(gsub("\\s+"; " ") | ltrimstr(" ") | rtrimstr(" "))
        | join("\u001f")'

      for i in "''${!feeds[@]}"; do
        [ -e "$tmp/$i" ] || continue
        xq -r "$filter" "$tmp/$i" ||
          echo "feeds: couldn't parse ''${feeds[$i]}" >&2
      done |
        while IFS=$'\x1f' read -r date channel link title; do
          when=$(date -d "$date" +%s 2>/dev/null) || when=0
          printf '%s\x1f%s\x1f%s\x1f%s\n' "$when" "$channel" "$link" "$title"
        done |
        sort -t $'\x1f' -k 1,1 -rn |
        while IFS=$'\x1f' read -r when channel link title; do
          printf '\e[1m'
          if [ "$when" -eq 0 ]; then
            printf '%10s' ""
          else
            printf '%(%Y-%m-%d)T' "$when"
          fi
          # OSC 8 hyperlink
          printf '  %s\e[22m  \e]8;;%s\e\\%s\e]8;;\e\\\n' "$channel" "$link" "$title"
        done |
        # without --use-color, less draws OSC 8 links with its plain
        # underline attribute, and u- maps that attribute to nothing
        less -R --color=u-
    '';
  };
}
