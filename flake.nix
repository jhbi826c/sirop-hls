{
  description = "Sirop development environment";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs =
    { self, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
    in
    {
      devShells = forAllSystems (
        pkgs:
        let
          jdk = pkgs.jdk17;

          python = pkgs.python3.withPackages (
            ps: with ps; [
              pip
              matplotlib
            ]
          );

          tex = pkgs.texliveMedium.withPackages (
            ps: with ps; [
              latexmk
              standalone
              varwidth
              tikz-timing
              cm-super
              type1cm
              dvipng
            ]
          );

          sirop = pkgs.writeShellScriptBin "sirop" ''
            root="$(${pkgs.git}/bin/git rev-parse --show-toplevel 2>/dev/null || pwd)"
            jar="$root/target/scala-2.12/sirop.jar"
            if [ ! -f "$jar" ]; then
              echo "sirop.jar not found at $jar; run 'sbt assembly' first" >&2
              exit 1
            fi
            exec ${jdk}/bin/java -jar "$jar" "$@"
          '';
        in
        {
          default = pkgs.mkShell {
            packages = [
              jdk
              (pkgs.sbt.override { jre = jdk; })
              pkgs.scalafmt
              pkgs.verilator
              pkgs.gnumake
              pkgs.git
              pkgs.cloc
              pkgs.nodejs
              pkgs.poppler-utils
              tex
              python
              sirop
            ];

            JAVA_HOME = jdk.home;

            shellHook = ''
              if [ ! -f src/main/resources/commit.txt ]; then
                git rev-parse --short HEAD > src/main/resources/commit.txt
              fi

              if [ ! -d .venv ]; then
                ${python}/bin/python -m venv --system-site-packages .venv
              fi
              source .venv/bin/activate

              req_hash="$(cat requirements.txt docs/requirements.txt | sha256sum | cut -d' ' -f1)"
              if [ "$(cat .venv/.requirements-hash 2>/dev/null)" != "$req_hash" ]; then
                pip install --disable-pip-version-check -q -r requirements.txt \
                  && echo "$req_hash" > .venv/.requirements-hash
              fi
            '';
          };
        }
      );
    };
}
