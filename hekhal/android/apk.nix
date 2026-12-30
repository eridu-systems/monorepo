# An APK of a program that is a library `libmain.so`, with SDL's activity and a directory of assets, made with the SDK's tools alone. The key that signs it is made here, for no store: Android takes an update only from the same key.
{
  runCommand,
  androidenv,
  jdk,
  zip,
}:
{
  main,
  sdl3,
  assets,
  sdkVersion,
}:
let
  sdk = androidenv.composeAndroidPackages {
    platformVersions = [ "36" ];
    buildToolsVersions = [ "36.0.0" ];
  };
  root = "${sdk.androidsdk}/libexec/android-sdk";
  tools = "${root}/build-tools/36.0.0";
  platform = "${root}/platforms/android-36/android.jar";
  key = runCommand "hekhal-android-key" { nativeBuildInputs = [ jdk ]; } ''
    keytool -genkeypair -keystore $out -storepass hekhal -alias hekhal -keyalg EC -validity 20000 -dname CN=hekhal
  '';
in
runCommand "hekhal.apk"
  {
    nativeBuildInputs = [
      jdk
      zip
    ];
  }
  ''
    cp ${./HekhalActivity.java} HekhalActivity.java
    mkdir -p classes package/lib/arm64-v8a
    javac -nowarn --release 17 -classpath ${platform} -d classes ${sdl3.src}/android-project/app/src/main/java/org/libsdl/app/*.java HekhalActivity.java
    ${tools}/d8 --release --lib ${platform} --min-api ${sdkVersion} --output package $(find classes -name '*.class')
    ${tools}/aapt2 link -o unaligned.apk --manifest ${./AndroidManifest.xml} -I ${platform} -A ${assets} --min-sdk-version ${sdkVersion} --target-sdk-version 36
    cp ${sdl3}/lib/libSDL3.so ${main}/lib/libmain.so package/lib/arm64-v8a
    chmod -R u+w package
    cd package
    # libraries are mapped from the file as it is
    zip -q -X -r -0 ../unaligned.apk lib
    zip -q -X ../unaligned.apk classes.dex
    cd ..
    ${tools}/zipalign -P 16 4 unaligned.apk aligned.apk
    ${tools}/apksigner sign --ks ${key} --ks-pass pass:hekhal --out $out aligned.apk
  ''
