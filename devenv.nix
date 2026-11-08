{ pkgs, ... }:

{
  packages = with pkgs; [
    gcc
    pkg-config
    jack2
    faust
    qt5.qtbase
    qt5.qtbase.dev
    libxcb
  ];

  enterShell = ''
    echo "Faust + JACK + Qt5 development environment"

    qxcb=$(find ${pkgs.qt5.qtbase} \
      -name libqxcb.so -print -quit)

    if [ -n "$qxcb" ]; then
      export QT_QPA_PLATFORM_PLUGIN_PATH="$(dirname "$qxcb")"
      export QT_QPA_PLATFORM=xcb
    else
      echo "WARNING: Qt XCB platform plugin not found"
    fi
  '';
}
