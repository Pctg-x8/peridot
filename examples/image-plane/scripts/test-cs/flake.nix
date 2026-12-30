{
  description = "test-cs";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
  };
  outputs =
    { nixpkgs, ... }:
    let
      target-systems = [
        "x86_64-linux"
        "aarch64-darwin"
      ];

      wasi-sdk =
        pkgs:
        pkgs.stdenv.mkDerivation {
          name = "wasi-sdk";
          src = fetchGit {
            url = "https://github.com/webassembly/wasi-sdk";
            rev = "9fb4359a262d524952469262f8be8c2fe5bd4de9"; # master @ 2026/12/30
            submodules = true;
          };
          nativeBuildInputs = [
            pkgs.git
            pkgs.cmake
            pkgs.ninja
            pkgs.clang
            pkgs.python3
            pkgs.cargo
          ];
          buildPhase = ''
            cmake -G Ninja -B build/toolchain -S . -DWASI_SDK_BUILD_TOOLCHAIN=ON
            cmake --build build/toolchain
          '';
          installPhase = ''
            cmake --build build/toolchain --target install
          '';
        };

      common-deps = pkgs: [
        pkgs.dotnet-sdk_10
        pkgs.wit-bindgen
        (wasi-sdk pkgs)
      ];
    in
    {
      devShells = builtins.foldl' (a: b: a // b) { } (
        map (
          system:
          let
            pkgs = import nixpkgs {
              inherit system;
              config.allowUnfree = true;
              config.android_sdk.accept_license = true;
            };
            platform-deps =
              if system == "x86_64-linux" then
                [
                ]
              else
                [ ];

            shell-set-common-env-vars = "";
            fishPrehook = pkgs.writeScriptBin "startup" ''
              # prepend devenv prompt
              functions -c fish_prompt __peridot_fish_prompt_org
              function fish_prompt
                # preserve status code
                set -l last_status $status
                printf "[test-cs] "
                echo "exit $last_status" | .
                __peridot_fish_prompt_org
              end
            '';
            platform-extra-setup-script = if system == "aarch64-darwin" then "" else "";
            mksh = if system == "x86_64-linux" then pkgs.mkShell else pkgs.mkShellNoCC;
          in
          {
            "${system}" = {
              default = mksh {
                buildInputs = common-deps pkgs ++ platform-deps;
                shellHook = ''
                  ${shell-set-common-env-vars}
                  ${platform-extra-setup-script}
                '';
              };
              fish = mksh {
                buildInputs = common-deps pkgs ++ platform-deps ++ [ pkgs.fish ];
                shellHook = ''
                  ${shell-set-common-env-vars}
                  ${platform-extra-setup-script}

                  exec ${pkgs.fish.outPath}/bin/fish -C "source ${fishPrehook}/bin/startup"
                '';
              };
            };
          }
        ) target-systems
      );
    };
}
