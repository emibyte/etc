{
  lib,
  config,
  ...
}: {
  programs = {
    # TODO(emi): factor this out into different files
    # configuration only, setting it as login shell has
    # to happen on system level (configuration.nix)
    zsh = {
      enable = true;

      # NOTE(emi): 26.05 use new default
      dotDir = "${config.xdg.configHome}/zsh";

      autosuggestion.enable = true;
      syntaxHighlighting.enable = true;
      enableCompletion = true;
      envExtra = ''
        export PATH="$HOME/go/bin:$PATH"
      '';

      oh-my-zsh = {
        enable = true;
        plugins = ["git"];
      };
    };

    bash = {
      enable = true;
      enableCompletion = true;
    };

    starship = {
      enable = true;
      enableZshIntegration = true;
      enableBashIntegration = true;
      settings = {
        add_newline = false;
        format = lib.strings.concatStrings [
          "[╭╴](238)$os"
          "$all[╰─󰁔](237) "
        ];

        character.disabled = true;
        battery.disabled = true;

        os = {
          disabled = false;
          style = "bold white";
          format = "[$symbol]($style)";

          symbols = {
            NixOS = " ";
            Arch = " ";
            Artix = " ";
            Debian = " ";
            Fedora = " ";
            Raspbian = " ";
            Gentoo = " ";
            Mint = " ";
            Alpine = " ";
            Linux = " ";
            Windows = " ";
          };
        };

        container = {format = "[󰏖]($style)";};
        python = {format = "[]($style)";};
        nodejs = {format = "[]($style)";};
        lua = {format = "[󰢱 ]($style) ";};
        rust = {format = "[]($style)";};
        java = {format = "[ ]($style) ";};
        c = {format = "[ ]($style) ";};
        golang = {format = "[]($style)";};
        docker_context = {format = "[ ]($style) ";};
        nix_shell = {format = "[ ]($style)";};

        username = {
          style_user = "white";
          style_root = "black";
          format = "[$user]($style) ";
          show_always = true;
        };

        directory = {
          truncation_length = 3;
          truncation_symbol = "…/";
          home_symbol = "󰋞 ";
          read_only_style = "#ff005f";
          read_only = "  ";
          format = "at [$path]($style)[$read_only]($read_only_style) ";

          substitutions = {
            "󰋞 /Documents" = "󰈙 ";
            "󰋞 /notes" = "󰈙 ";

            "󰋞 /Downloads" = " ";
            "󰋞 /downloads" = " ";

            "󰋞 /Music" = " ";
            "󰋞 /Pictures" = " ";
            "󰋞 /Videos" = " ";

            "󰋞 /src" = "󱌢 ";
            "󰋞 /stdy" = "󰑴 ";
            "󰋞 /.config" = " ";
          };
        };

        git_branch = {
          symbol = "󰊢 ";
          format = "on [$symbol$branch]($style)";
          truncation_length = 4;
          truncation_symbol = "…/";
          style = "bold green";
        };

        git_status = {
          format = "[\\($all_status$ahead_behind\\)]($style) ";
          style = "bold green";
          conflicted = "🏳";
          up_to_date = " ";
          untracked = " ";
          ahead = "⇡\${count}";
          diverged = "⇕⇡\${ahead_count}⇣\${behind_count}";
          behind = "⇣\${count}";
          stashed = "󰏗 ";
          modified = " ";
          staged = "[++\\($count\\)](green)";
          renamed = "󰖷 ";
          deleted = " ";
        };
      };
    };

    direnv = {
      enable = true;
      nix-direnv.enable = true;
    };

    fzf.enable = true;

    bat.enable = true;

    zoxide = {
      enable = true;
      enableZshIntegration = true;
      enableBashIntegration = true;
    };

    eza = {
      enable = true;
      icons = "auto";

      enableZshIntegration = true;
      enableBashIntegration = true;

      extraOptions = [
        "--header"
        "--group"
        "--group-directories-first"
        "--long"
      ];
    };
  };
}
