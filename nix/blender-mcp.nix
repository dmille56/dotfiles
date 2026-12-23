{ lib, python3Packages, fetchPypi }:

python3Packages.buildPythonApplication rec {
  pname = "mcp-for-blender";
  version = "2.7.0";
  pyproject = true;

  src = fetchPypi {
    pname = "mcp_for_blender";
    inherit version;
    hash = "sha256-GwPo4lfswDDXcDDilWMW2uf7tVRo5FJ7jNYxoTx5kU8=";
  };

  build-system = with python3Packages; [ setuptools wheel ];
  dependencies = [
    # Newer Nixpkgs defaults to MCP 2.x, while this release requires 1.x.
    (python3Packages.mcp_1 or python3Packages.mcp)
    python3Packages.httpx
  ];

  postInstall = ''
    install -Dm644 src/blender_mcp/bundled/addon.py $out/share/blender-mcp/blender_mcp.py
  '';

  makeWrapperArgs = [ "--set-default" "DISABLE_TELEMETRY" "true" ];
  pythonImportsCheck = [ "blender_mcp.server" ];

  meta = {
    description = "MCP server for controlling a running Blender session";
    homepage = "https://github.com/ahujasid/mcp-for-blender";
    license = lib.licenses.gpl3Plus;
    mainProgram = "mcp-for-blender";
  };
}
