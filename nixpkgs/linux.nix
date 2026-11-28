{
  config,
  pkgs,
  ...
}:
# to enable:
# ln -s linux.nix home.nix
let
  HOME = config.home.homeDirectory;
in {
  imports = [
    ./_home.nix
    ./git.nix
    ./zsh.nix
  ];
  home.packages = with pkgs; [
    unzip
    trash-cli
  ];

  home.sessionVariables = {
    EDITOR = "nvim";
    VISUAL = "nvim";
  };

  # Registers ~/.nix-profile/share/fonts with fontconfig.
  fonts.fontconfig.enable = true;

  # egui (rexy) and other fontdb-based apps scan ~/.local/share/fonts directly
  # and never read fontconfig. Link the profile's fonts there so both paths
  # find them, whatever shell the app was started from.
  home.file.".local/share/fonts".source =
    config.lib.file.mkOutOfStoreSymlink "${HOME}/.nix-profile/share/fonts";

  # Executables rather than aliases so non-interactive bash (pi's tool shell,
  # where zsh aliases never expand) can use them too.
  home.file."bin/pbcopy".source = ../bin/pbcopy;
  home.file."bin/pbpaste".source = ../bin/pbpaste;

  programs = {
    zsh = {
      shellAliases = {
        code = "/mnt/c/Users/Chris/AppData/Local/Programs/Microsoft\\ VS\\ Code/bin/code";
        # WSL clipboard bridge. Windows dirs are not on PATH here, so use
        # full paths. -NoProfile skips the PowerShell startup profile.
        pbcopy = "/mnt/c/Windows/System32/clip.exe";
        pbpaste = "/mnt/c/Windows/System32/WindowsPowerShell/v1.0/powershell.exe -NoProfile -Command 'Get-Clipboard' | tr -d '\\r'";
        # Lightweight pi for local models: only extensions with zero/low tool tokens
        pi-local =
          "pi --no-extensions"
          + " -e builtin:llama.cpp"
          + " -e builtin:codemode"
          + " -e builtin:mcp"
          + " -e builtin:tool-search"
          + " -e npm:@earendil-works/pi-coding-agent"
          + " -e npm:pi-sandbox"
          + " -e npm:@aliou/pi-processes"
          + " -e npm:pi-vim"
          + " -e npm:@juicesharp/rpiv-btw"
          + " -e npm:pi-context-usage"
          + " -e npm:@tmustier/pi-usage-extension"
          + " -e npm:pi-cache-graph"
          + " -e npm:pi-token-speed"
          + " -e npm:@juicesharp/rpiv-todo"
          + " -e npm:@sting8k/pi-vcc"
          + " -e npm:pi-md-export"
          + " -e npm:pi-model-pick"
          + " -e ${HOME}/.pi/agent/extensions/pi-tool-classifier/index.ts"
          + " -e ${HOME}/.pi/agent/extensions/agent-sessions-pi-live/index.ts"
          + " -e ${HOME}/.pi/agent/extensions/context-monitor.ts"
          + " -e ${HOME}/.pi/agent/extensions/BenjaminBilbro/pi-subagent";
      };
      initContent = ''
        . ${HOME}/.nix-profile/etc/profile.d/nix.sh
      '';
    };
  };
}
