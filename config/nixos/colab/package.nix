# Google's Colab CLI (`colab`), pinned to the wheels of its release and of the two dependencies nixpkgs lacks.
# An update is a bump of the versions and hashes (https://pypi.org/project/google-colab-cli/).
{ python3Packages, fetchurl }:
let
  wheel =
    {
      pname,
      version,
      url,
      hash,
      dependencies,
    }:
    python3Packages.buildPythonPackage {
      inherit pname version dependencies;
      format = "wheel";
      src = fetchurl { inherit url hash; };
    };

  jupyter-mimetypes = wheel {
    pname = "jupyter-mimetypes";
    version = "0.2.0";
    url = "https://files.pythonhosted.org/packages/72/45/cb4671e13fed39f721066ad1a00714d4b607982b8d3e97a25f836198d1df/jupyter_mimetypes-0.2.0-py3-none-any.whl";
    hash = "sha256-5tzZiSWOP8lENltlbZFzGRUX4OOTvYeOl85QDls4hSc=";
    dependencies = with python3Packages; [
      pyarrow
      typing-extensions
    ];
  };

  jupyter-kernel-client = wheel {
    pname = "jupyter-kernel-client";
    version = "0.9.0";
    url = "https://files.pythonhosted.org/packages/7a/68/287315ba355aa93bda2e344de5febc45e6de1b47d8f4a5b69400b24cfdfd/jupyter_kernel_client-0.9.0-py3-none-any.whl";
    hash = "sha256-d6y48vc42XYl1r0B7ozyHE1ZeQt7pGQQhxLbOHBBbyA=";
    dependencies = with python3Packages; [
      jupyter-client
      jupyter-core
      jupyter-mimetypes
      requests
      traitlets
      typing-extensions
      websocket-client
    ];
  };
in
wheel {
  pname = "google-colab-cli";
  version = "0.8.0";
  url = "https://files.pythonhosted.org/packages/b3/c8/de81c525ebcb72e8e4f084b56b9502c1dbeeed9cead8475caa735ceb0402/google_colab_cli-0.8.0-py3-none-any.whl";
  hash = "sha256-XmI9CzTm76hOqBVx0M7GAJngauvn6jRexi9T6BDaLsE=";
  dependencies =
    (with python3Packages; [
      click
      filelock
      google-auth
      google-auth-oauthlib
      html2text
      keyring
      nbformat
      packaging
      prompt-toolkit
      pydantic
      pygments
      requests
      rich
      typer
      typing-extensions
      websocket-client
    ])
    ++ [ jupyter-kernel-client ];
}
