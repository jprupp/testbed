# A flake without inputs, which builds at once: a script that greets
{
  outputs = _: {
    packages = builtins.listToAttrs (map (system: {
      name = system;
      value.greeter = derivation {
        name = "greeter";
        inherit system;
        builder = "/bin/sh";
        # the Nix of the container builds without a sandbox, with its own tools
        PATH = "/root/.nix-profile/bin";
        args = [
          "-c"
          ''
            mkdir -p "$out/bin"
            printf '#!/bin/sh\necho "a flake greets $1"\n' > "$out/bin/greet"
            chmod +x "$out/bin/greet"
          ''
        ];
      };
    }) [ "x86_64-linux" "aarch64-linux" ]);
  };
}
