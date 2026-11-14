{inputs, ...}: {
  flake.modules.homeManager.yazi = {
    config,
    pkgs,
    ...
  }: let
    # grouped brace globs from the f3d.yazi readme, yazi caps preloaders at 16
    f3dRules =
      map (exts: {
        url = "*.{${exts}}";
        run = "f3d";
      }) [
        "3ds,3mf,abc,amf,dae,drc,dxf,fbx,glb,gltf,mdl,obj,off,ply,stl,usd,usda,usdc,usdz,vrml,wrl,x" # Meshes and scenes
        "brep,ifc,iges,igs,p21,step,stp,stpnc,xbf" # CAD and BIM
        "bpf,csd,gml,las,laz,pcd,pts,ptx,qi,sbet,slpk" # Point clouds and GIS
        "splat,spz" # Gaussian splats
        "cdf,dcm,ex2,exo,mha,mhd,nc,ncdf,nhdr,nrrd,vdb,vti,vtk,vtkhdf,vtm,vtp,vtr,vts,vtu" # Scientific and volumetric data
      ];
  in {
    home.packages = [
      pkgs.assimp # 3D model import library, used by f3d.yazi for model stats
      (config.lib.nixGL.wrap pkgs.f3d) # Fast and minimalist 3D viewer, renders previews for f3d.yazi
    ];

    # Blazingly fast terminal file manager
    programs.yazi = {
      enable = true;
      initLua = ../resources/yazi/init.lua;
      plugins = {
        f3d = inputs.f3d-yazi;
        yamb = inputs.yamb;
        zoom = pkgs.yaziPlugins.zoom; # f3d.yazi hands zooming non-model files over to it
        glow = pkgs.yaziPlugins.glow;
      };
      keymap.mgr.prepend_keymap = [
        {
          on = "<A-=>";
          run = "plugin f3d 1";
          desc = "Zoom in preview";
        }
        {
          on = "<A-->"; # plain `-` is yazi's symlink key
          run = "plugin f3d -1";
          desc = "Zoom out preview";
        }
        {
          on = ["g" "."];
          run = "hidden toggle";
          desc = "toggle showing hidden files";
        }

        # yamb bookmarks
        {
          on = ["u" "a"];
          run = "plugin yamb -- save";
          desc = "Add bookmark";
        }
        {
          on = ["u" "g"];
          run = "plugin yamb -- jump_by_key";
          desc = "Jump bookmark by key";
        }
        {
          on = ["u" "G"];
          run = "plugin yamb -- jump_by_fzf";
          desc = "Jump bookmark by fzf";
        }
        {
          on = ["u" "d"];
          run = "plugin yamb -- delete_by_key";
          desc = "Delete bookmark by key";
        }
        {
          on = ["u" "D"];
          run = "plugin yamb -- delete_by_fzf";
          desc = "Delete bookmark by fzf";
        }
        {
          on = ["u" "A"];
          run = "plugin yamb -- delete_all";
          desc = "Delete all bookmarks";
        }
        {
          on = ["u" "r"];
          run = "plugin yamb -- rename_by_key";
          desc = "Rename bookmark by key";
        }
        {
          on = ["u" "R"];
          run = "plugin yamb -- rename_by_fzf";
          desc = "Rename bookmark by fzf";
        }
      ];
      settings = {
        mgr = {
          show_hidden = false;
        };
        plugin = {
          prepend_preloaders = f3dRules;
          prepend_previewers = f3dRules;
          prepend_spotters = f3dRules;
        };
        opener.open = [
          {
            run = ''xdg-open %s1'';
            desc = "Open";
            orphan = true;
          }
        ];
        opener.play = [
          {
            run = ''mpv %s'';
            desc = "play video";
            orphan = true;
          }
        ];
      };
    };
  };
}
