{
	description = "Haskell Development Shell";

	inputs = {
		nixpkgs.url = "github:nixos/nixpkgs?ref=nixpkgs-unstable";
	};

	outputs = { nixpkgs, ... } @ inputs:
	let
		system = "x86_64-linux";
		pkgs = import inputs.nixpkgs { inherit system; };
	in
	{
		devShells.${system}.default = pkgs.mkShell {
			packages = with pkgs; [
				ghc

				# Aliases
				(writeShellScriptBin "a" "runghc -Wall -isrc app/Main.hs")
				(writeShellScriptBin "run-tests" "runghc -Wall -isrc test/TestSuite.hs")
			];
		};
	};
}
