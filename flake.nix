{
	description = "Haskell Development Shell";

	inputs = {
		nixpkgs.url = "github:nixos/nixpkgs?ref=nixpkgs-unstable";
	};

	outputs = { nixpkgs, ... } @ inputs:
	let
		system = "x86_64-linux";
		pkgs = import inputs.nixpkgs { inherit system; };
		repoRoot = "cd \"$(git rev-parse --show-toplevel)\"";
	in
	{
		devShells.${system}.default = pkgs.mkShell {
			packages = with pkgs; [
				ghc

				# Aliases
				(writeShellScriptBin "a" "${repoRoot}; runghc -Wall -isrc app/Main.hs")
				(writeShellScriptBin "run-tests" "${repoRoot}; runghc -Wall -isrc test/TestSuite.hs")
				(writeShellScriptBin "repl" "${repoRoot}; ghci -isrc app/Main.hs")
			];
		};
	};
}
