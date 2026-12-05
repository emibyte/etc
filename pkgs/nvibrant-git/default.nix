{
  stdenv,
  fetchFromGitHub,
  meson,
  ninja,
  pkg-config,
}: let
  openGpu = fetchFromGitHub {
    owner = "NVIDIA";
    repo = "open-gpu-kernel-modules";
    rev = "620.73.04";
    hash = "sha256-+GPU2bXC/QWZTt0eH3dTvI0bMAta1GCdU2WFI4E4LWE=";
  };
in
  stdenv.mkDerivation (finalAttrs: {
    pname = "nvibrant";
    version = "1.2.1";

    src = fetchFromGitHub {
      owner = "Tremeschin";
      repo = "nVibrant";
      rev = "v${finalAttrs.version}";
      fetchSubmodules = false;
      hash = "sha256-M83WSQiJwzFZl8ECkZjKigvLTlMkzRa6o2hqPOt1378=";
    };

    nativeBuildInputs = [meson ninja pkg-config];

    postPatch = ''
      rm -rf open-gpu
      cp -r ${openGpu} open-gpu
      chmod -R u+w open-gpu
    '';

    mesonBuildType = "release";

    installPhase = ''
      runHook preInstall
      install -Dm755 nvibrant $out/bin/nvibrant
      runHook postInstall
    '';
  })
