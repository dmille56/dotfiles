{ pkgs }:

let
  inherit (pkgs) lib stdenv makeWrapper bash gawk rofi;
  buku = pkgs.buku.overrideAttrs (old: {
    postPatch = (old.postPatch or "") + ''
      if ! grep -Eq '^[[:space:]]*__version__[[:space:]]*=' buku.py; then
        echo "Could not find Buku's __version__ assignment in buku.py" >&2
        exit 1
      fi
      sed -i -E "s|^[[:space:]]*__version__[[:space:]]*=.*$|__version__ = '${pkgs.buku.version}'|" buku.py
    '';
  });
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
