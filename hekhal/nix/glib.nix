# GLib without its translations, 10 MB of messages that no window shows.
{ glib }:
glib.overrideAttrs (old: {
  doCheck = false;
  postFixup = old.postFixup or "" + ''
    rm -r $out/share/locale
  '';
})
