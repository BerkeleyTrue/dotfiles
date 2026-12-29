{
  description = "Berkeley's Dotfile Emporium";

  inputs = {
    nixpkgs.url = "github:nixOS/nixpkgs/nixos-unstable";

    home-manager.url = "github:nix-community/home-manager";
    home-manager.inputs.nixpkgs.follows = "nixpkgs";

    sops-nix.url = "github:Mic92/sops-nix";

    flatpak.url = "github:gmodena/nix-flatpak";

    catppuccin.url = "github:catppuccin/nix";
    catppuccin.inputs.nixpkgs.follows = "nixpkgs";

    pam-shim.url = "github:Cu3PO42/pam_shim";
    pam-shim.inputs.nixpkgs.follows = "nixpkgs";

    # uses 26.11
    icedshell.url = "github:BerkeleyTrue/icedshell";

    kanban.url = "git+https://forgejo.r3dm.com/bt/kanban.git";
    kanban.inputs.nixpkgs.follows = "nixpkgs";

    kotlin-lsp.url = "git+https://forgejo.r3dm.com/bt/kotlin-lsp-flake.git";
    kotlin-lsp.inputs.nixpkgs.follows = "nixpkgs";

    # flake parts/dentritic
    flake-parts.url = "github:hercules-ci/flake-parts";
    flake-parts.inputs.nixpkgs-lib.follows = "nixpkgs";
    ## import files automatically by directory
    import-tree.url = "github:vic/import-tree";

    nixgl.url = "github:nix-community/nixGL";
    nixgl.inputs.nixpkgs.follows = "nixpkgs";

    parinfer-rust.url = "github:PhilTaken/parinfer-rust";
    parinfer-rust.inputs.nixpkgs.follows = "nixpkgs";

    # Yazi previewer for 3D models
    f3d-yazi.url = "github:DervexDev/f3d.yazi";
    f3d-yazi.flake = false;

    # Yazi bookmarks manager
    yamb.url = "github:h-hg/yamb.yazi";
    yamb.flake = false;
  };

  outputs = inputs @ {flake-parts, ...}:
    flake-parts.lib.mkFlake {inherit inputs;} {
      systems = ["x86_64-linux"];
      imports = [
        (inputs.import-tree ./modules)
      ];
    };
}
