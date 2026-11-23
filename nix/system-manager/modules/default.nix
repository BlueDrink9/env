{
  config,
  lib,
  pkgs,
  ...
}:

{
  imports = [
    #   /etc/local-packages.nix
    /etc/system-manager.nix
    #   # ./vr.nix
    ./hardware/tobii5.nix
  ];
  config = {
    nixpkgs.hostPlatform = "x86_64-linux";
    system-manager.allowAnyDistro = true;

    environment.systemPackages =
      with pkgs;
      let
        reboot_to_windows_script = (
          writeShellScriptBin "reboot_to_windows" ''
            sudo ${pkgs.systemd}/bin/bootctl set-oneshot auto-windows && reboot
          ''
        );

      in
      [

        reboot_to_windows_script
        (makeDesktopItem {
          name = "Reboot to Windows";
          desktopName = "Reboot to Windows";
          exec = "${reboot_to_windows_script}/bin/reboot_to_windows";
          icon = ./img/win10_coloured.ico;
          terminal = true;
        })

        (pkgs.writeScriptBin "reset-tobii-hub" (
          builtins.readFile ../../../shell/scripts/reset-tobii-hub.py
        ))

        efibootmgr
        # set_next_boot
        #writeShellScriptBin adds shebang, writeScriptBin doesn't. Testing which is better.
        (writeShellScriptBin "reboot_to_firmware" ''
          sudo ${pkgs.systemd}/bin/bootctl set-oneshot auto-reboot-to-firmware-setup && reboot
        '')

      ];

    environment.etc."sudoers.d/system-manager-options".text = ''
      # Check system manager bin dir, for pwless scripts run as just their bin name rather than full path.
      Defaults secure_path="/run/system-manager/sw/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin"
    '';

    # eg
    # environment.etc."sudoers.d/pwless_scripts".text = ''
    #   my_user ALL = (root) NOPASSWD: /run/system-manager/sw/bin/reset-tobii-hub
    #   my_user ALL = (root) NOPASSWD: /run/system-manager/sw/bin/reboot_to_windows
    #   my_user ALL = (root) NOPASSWD: /run/system-manager/sw/bin/reboot_to_firmware
    # '';

    environment.etc."profile.d/editor".text = ''
      export VISUAL=${pkgs.neovim}/bin/nvim
    '';

    # "Activation" script to reload udev rules, in case sys-mgr has changed them.
    systemd.services.reload-udev-rules = {
      description = "Reload udev rules";
      enable = true;
      # Start when sysmgr acviates
      wantedBy = [ "system-manager.target" ];
      after = [ "systemd-udevd.service" ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
      };
      script = ''
        ${pkgs.systemd}/bin/udevadm control --reload-rules
        ${pkgs.systemd}/bin/udevadm trigger
      '';
    };

    systemd.services.clearShellCaches = {
      # In my shell settings.sh I maintain a cache of shell plugin
      # activation scripts, eg eval "$(direnv hook sh)"
      # However, sometimes they use the path to the nix store, so the cache
      # needs to be invalidated whenever the nix store might have updated.
      description = "Clear shell init cache for all users";
      enable = true;
      # Start when sysmgr acviates
      wantedBy = [ "system-manager.target" ];
      after = [ "systemd-udevd.service" ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
      };
      script = ''
        # Clear cache for all standard users
        for user_home in /home/*; do
          # Correct NixOS pattern
          if [ -n "$DRY_RUN" ]; then
            echo "Dry run: skipping cache deletion for $user_home"
          else
            rm -rf "$user_home/.cache/shell-init-cache"
          fi
        done
      '';
    };

    # Limit persistent journal storage and retention.
    environment.etc."systemd/journald.conf.d/60-disk-retention.conf".text = ''
      [Journal]
      SystemMaxUse=500M
      SystemKeepFree=1G
      MaxRetentionSec=14day
    '';

    # Limit the total size of externally stored crash dumps.
    environment.etc."systemd/coredump.conf.d/60-disk-retention.conf".text = ''
      [Coredump]
      MaxUse=1G
      KeepFree=2G
    '';

    # Periodic cleanup of disposable system caches and retained logs.
    systemd.services.periodic-disk-cleanup = {
      description = "Clean Fedora disk caches and retained logs";
      enable = true;

      script = ''
        set -eu

        # Force cleanup of old archived journal files.
        /usr/bin/journalctl --vacuum-size=500M --vacuum-time=14d

        # DNF5 is used on current Fedora releases; keep a DNF fallback.
        if [ -x /usr/bin/dnf5 ]; then
          /usr/bin/dnf5 clean packages
        elif [ -x /usr/bin/dnf ]; then
          /usr/bin/dnf clean packages
        fi

        # Clean unused runtimes from the system-wide Flatpak installation.
        # This does not clean per-user Flatpak installations.
        if [ -x /usr/bin/flatpak ]; then
          /usr/bin/flatpak uninstall --system --unused --noninteractive
        fi
      '';

      serviceConfig = {
        Type = "oneshot";
        User = "root";
      };

    };

    systemd.timers.periodic-disk-cleanup = {
      enable = true;
      wantedBy = [ "timers.target" ];

      timerConfig = {
        OnCalendar = "weekly";
        Persistent = true;
        RandomizedDelaySec = "1h";
      };
    };

    systemd.tmpfiles = {
      rules = [
        # Delete akmods not accessed in 30 days
        "e /var/cache/akmods - - - a:30d"
        # "D /var/tmp/system-manager 0755 root root -"
      ];
    };

  };
}
