set PATH ~/.local/bin ~/.cargo/bin $PATH

if status is-interactive
  set -U fish_greeting
  set -g fish_transient_prompt 1

  set -gx GO_PATH "$HOME/.local/share/go"
  set -gx NPM_CONFIG_IGNORE_SCRIPTS "true"

  fish_add_path /var/lib/flatpak/exports/bin

  if type -q fdfind
    alias fd fdfind
  end

  alias re 'exec $SHELL'
  alias rm 'rm -i'

  if type -q timew
    alias tt='timew'
    alias tts='timew summary'
  end

  function ud
    if test (count $argv) -lt 2
        echo "Usage: ud COMMAND LABEL [OPTIONS]" >&2
        return 2
    end

    set command $argv[1]
    set label $argv[2]
    set device "/dev/disk/by-label/$label"

    command udisksctl $command -b "$device" $argv[3..-1]
  end
  complete -c ud -f
  complete -c ud -n '__fish_is_first_arg' \
    -a 'mount unmount unlock lock info status loop-setup loop-delete'
  complete -c ud \
    -n '__fish_seen_subcommand_from mount unmount unlock lock info status loop-setup loop-delete' \
    -a '(for p in /dev/disk/by-label/*
      test -e "$p"; or continue
      string escape -- (basename "$p")
    end)'
  complete -c ud -n '__fish_seen_subcommand_from mount' \
    -s o -l options -r \
    -a 'ro rw nosuid nodev noexec noatime relatime sync dirsync'

  if type -q direnv
    direnv hook fish | source
  end
  if type -q zoxide
    zoxide init fish | source
  end
  if type -q mise
    mise activate fish | source
  end

  alias bw="flatpak run --command=bw com.bitwarden.desktop"

  function clip
    base64 | tr -d '\n' | xargs -I{} printf '\033Ptmux;\033\033]52;c;{}\007\033\\'
  end

  fish_config prompt choose astronaut

  if test -f ~/.local.fish
    source ~/.local.fish
  end
end

# Added by git-ai installer on Fri Jul 10 18:24:18 IST 2026
fish_add_path -g "/home/rohan.guest/.git-ai/bin"
