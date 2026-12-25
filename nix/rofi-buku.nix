{ pkgs }:

let
  inherit (pkgs) lib stdenv makeWrapper bash gawk rofi;
  buku =
    if pkgs.buku.version == "5.1.1" then
      pkgs.buku.overrideAttrs (old: {
        postPatch = (old.postPatch or "") + ''
          substituteInPlace buku.py --replace-fail "__version__ = '5.1'" "__version__ = '5.1.1'"
        '';
      })
    else
      pkgs.buku;
in

stdenv.mkDerivation {
  pname = "rofi-buku";
  version = "1.0";

  passthru = { inherit buku; };

  src = builtins.fetchGit {
    url = "https://github.com/knatsakis/rofi-buku";
    rev = "e483b5a94102f06627b603e70dceba91487726a0";
  };
  
  nativeBuildInputs = [ makeWrapper ];
  
  buildPhase = ''
    echo "Skipping the build phase. "
  '';
  
  installPhase = ''
    mkdir -p $out/bin
    cp config.buku $out/bin/rofi-buku.config
    cp rofi-buku $out/bin/rofi-buku
    wrapProgram $out/bin/rofi-buku \
      --prefix PATH : ${lib.makeBinPath [ bash buku gawk rofi stdenv ]}
  '';
}
