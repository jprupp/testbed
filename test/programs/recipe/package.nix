{ writeShellScriptBin }: writeShellScriptBin "greet" (builtins.readFile ./greet.sh)
