{ lib, python3Packages, fetchPypi, uv, ruff }:

let
  # comfy-cli pins these ranges, while nixpkgs has moved ahead.
  mixpanelCompat = python3Packages.mixpanel.overridePythonAttrs (_: {
    version = "4.10.1";
    src = fetchPypi {
      pname = "mixpanel";
      version = "4.10.1";
      hash = "sha256-Kaa1dz3TTwXPjiSfTh0W57YoDWtYiUVRzpparXcAoRU=";
    };
    dependencies = with python3Packages; [ six requests urllib3 ];
    doCheck = false;
  });
  posthogCompat = python3Packages.posthog.overridePythonAttrs (_: {
    version = "7.62.0";
    src = fetchPypi {
      pname = "posthog";
      version = "7.62.0";
      hash = "sha256-tbtTvzq2NMz+OorGteo/pQKwGdtLVTE/kp8XBr6gmKc=";
    };
    doCheck = false;
  });
  semverCompat = python3Packages.semver.overridePythonAttrs (_: {
    version = "3.0.2";
    src = fetchPypi {
      pname = "semver";
      version = "3.0.2";
      hash = "sha256-YlOts5xw9uUa/tL6cVK81BTEEShgiPtLnv+xM4hatMw=";
    };
    doCheck = false;
  });
in
python3Packages.buildPythonApplication rec {
  pname = "comfy-cli";
  version = "1.27.0";
  pyproject = true;

  src = fetchPypi {
    pname = "comfy_cli";
    inherit version;
    hash = "sha256-b5Ruuh7EvMWtPAqo/8g0l648ylS46AkemStph5WPHuA=";
  };

  build-system = with python3Packages; [ setuptools ];

  dependencies = with python3Packages; [
    certifi
    charset-normalizer
    cookiecutter
    gitpython
    httpx
    mixpanelCompat
    packaging
    pathspec
    posthogCompat
    psutil
    pyyaml
    questionary
    requests
    rich
    semverCompat
    tomlkit
    typer
    typing-extensions
    websocket-client
    imageio-ffmpeg
    blake3
  ];

  # comfy-cli invokes these tools as subprocesses. Keep them in the Nix closure
  # and PATH without installing their PyPI distributions into the Python env.
  pythonRemoveDeps = [ "ruff" "uv" ];
  makeWrapperArgs = [ "--prefix" "PATH" ":" "${uv}/bin:${ruff}/bin" ];
  pythonImportsCheck = [ "comfy_cli" ];

  meta = {
    description = "Command-line interface for ComfyUI";
    homepage = "https://github.com/Comfy-Org/comfy-cli";
    license = lib.licenses.gpl3Only;
    mainProgram = "comfy";
    platforms = lib.platforms.linux;
  };
}
