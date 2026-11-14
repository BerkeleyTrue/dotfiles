# Every file in resources/claude/skills/<name>.md
# is linked to ~/.claude/skills/<name>/SKILL.md on switch.
{
  flake.modules.homeManager.claude = {
    pkgs,
    lib,
    ...
  }: let
    skills-dir = ../resources/claude/skills;

    skill-files =
      lib.filterAttrs
      (name: type: type == "regular" && lib.hasSuffix ".md" name)
      (builtins.readDir skills-dir);
  in {
    home.packages = [
      pkgs.claude-code # A command line interface for Claude AI
    ];

    home.file =
      {
        # user memory, loaded into every session
        ".claude/CLAUDE.md".source = ../resources/claude/CLAUDE.md;
      }
      // lib.mapAttrs'
      (file: _:
        lib.nameValuePair
        ".claude/skills/${lib.removeSuffix ".md" file}/SKILL.md"
        {source = skills-dir + "/${file}";})
      skill-files;
  };
}
