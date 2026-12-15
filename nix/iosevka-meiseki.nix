{ buildNpmPackage, fetchFromGitHub, ttfautohint-nox, lib }:

buildNpmPackage {
  pname = "iosevka-meiseki-sans";
  version = "34.9.2";

  src = fetchFromGitHub {
    owner = "be5invis";
    repo = "Iosevka";
    rev = "81f991a8e4bae8c973f070dc3c4e593df0b195ea";
    hash = "sha256-/wT9TH212ytHM8nntUc9Hh+jMPtaA0WbFdavlFvH/s0=";
  };
  npmDepsHash = "sha256-s5LRnu0uf3A5regz69utkA0rn8ntA0TM594r/1ZCuwo=";
  nativeBuildInputs = [ ttfautohint-nox ];

  # Use the upstream revision date for font timestamps and the copyright year.
  env.SOURCE_DATE_EPOCH = "1795703179";
  preBuild = ''
    year=$(date -u -d "@$SOURCE_DATE_EPOCH" +%Y)
    substituteInPlace params/parameters.toml --replace-fail '{{currentYear}}' "$year"
    cp ${./iosevka-meiseki-build-plans.toml} private-build-plans.toml
    npmBuildFlagsArray=(-- woff2::IosevkaMeisekiSans "--jCmd=$NIX_BUILD_CORES")
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p "$out"
    for face in Regular Italic Bold BoldItalic; do
      install -m644 "dist/IosevkaMeisekiSans/WOFF2/IosevkaMeisekiSans-$face.woff2" \
        "$out/iosevka-meiseki-sans-''${face,,}.woff2"
    done
    install -m644 LICENSE.md "$out/iosevka-meiseki-sans-license.txt"
    runHook postInstall
  '';

  meta.license = lib.licenses.ofl;
}
