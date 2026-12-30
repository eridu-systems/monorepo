# qgnomeplatform reads cursor-blink-time but not cursor-blink, and maps
# anything under 100ms to 1200 rather than to Qt's "don't blink", which is 0.
# qgnomeplatform-qt6 is an override of this one, so it inherits the fix.
_: prev: {
  qgnomeplatform = prev.qgnomeplatform.overrideAttrs (old: {
    postPatch = (old.postPatch or "") + ''
      substituteInPlace src/common/gnomesettings.cpp \
        --replace-fail \
          'getSettingsProperty<int>(QStringLiteral("cursor-blink-time"))' \
          '(g_settings_get_boolean(m_settings, "cursor-blink") ? getSettingsProperty<int>(QStringLiteral("cursor-blink-time")) : 0)' \
        --replace-fail \
          'if (cursorBlinkTime >= 100) {' \
          'if (cursorBlinkTime >= 100 || cursorBlinkTime == 0) {'
    '';
  });
}
