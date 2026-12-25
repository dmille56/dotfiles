{ lib, python3Packages, fetchPypi }:

let
  mcpSdk = python3Packages.mcp_2 or python3Packages.mcp;
in
assert lib.versionAtLeast mcpSdk.version "2.3.0";
python3Packages.buildPythonApplication rec {
  pname = "comfy-mcp";
  version = "0.14.0";
  pyproject = true;

  src = fetchPypi {
    pname = "comfy_mcp";
    inherit version;
    hash = "sha256-O/qUC86Upg1J253aqbLCKPAL2XGZYyt/iY9BafK8d4Y=";
  };

  build-system = with python3Packages; [ setuptools ];
  dependencies = with python3Packages; [
    mcpSdk
    pydantic
    anyio
    uvicorn
  ];

  pythonImportsCheck = [ "comfy_mcp.server" ];

  meta = {
    description = "MCP server for driving a local ComfyUI installation";
    homepage = "https://github.com/Comfy-Org/comfy-mcp";
    license = lib.licenses.agpl3Plus;
    mainProgram = "comfy-mcp";
    platforms = lib.platforms.linux;
  };
}
