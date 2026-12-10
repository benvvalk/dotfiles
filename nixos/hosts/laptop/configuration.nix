# Edit this configuration file to define what should be installed on
# your system. Help is available in the configuration.nix(5) man page, on
# https://search.nixos.org/options and in the NixOS manual (`nixos-help`).

{ config, pkgs, ... }:

{
  imports =
    [ # Include the results of the hardware scan.
      ./hardware-configuration.nix
      ../../common/configuration.nix
    ];

  nix.settings.experimental-features = ["nix-command" "flakes"];

  # Use the systemd-boot EFI boot loader.
  boot.loader.systemd-boot.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;

  networking.hostName = "nixos"; # Define your hostname.
  # networking.wireless.enable = true;  # Enables wireless support via wpa_supplicant.

  # Configure network proxy if necessary
  # networking.proxy.default = "http://user:password@proxy:port/";
  # networking.proxy.noProxy = "127.0.0.1,localhost,internal.domain";

  # Enable networking
  networking.networkmanager.enable = true;

  # Set your time zone.
  time.timeZone = "America/Toronto";

  # Select internationalisation properties.
  i18n.defaultLocale = "en_CA.UTF-8";

  # Enable the GNOME Desktop Environment.
  services.displayManager.gdm.enable = true;
  services.desktopManager.gnome.enable = true;

  # Enable and configure X11 server (for EXWM)
  services.xserver = {
    enable = true;
    dpi = 209;
    upscaleDefaultCursor = true;
  };

  #---------------------------------------------------------
  # Hardware graphics acceleration
  #
  # Note: My CPU model is Intel i5-1135G7 @ 2.40GHz with "Iris Xe"
  # integrated GPU.
  #
  # I copied these settings from:
  # from https://wiki.nixos.org/wiki/Intel_Graphics
  #---------------------------------------------------------

  services.xserver.videoDrivers = [ "modesetting" ];

  hardware.graphics = {
    enable = true;
    extraPackages = with pkgs; [
      # Required for modern Intel GPUs (Xe iGPU and ARC)
      intel-media-driver     # VA-API (iHD) userspace
      vpl-gpu-rt             # oneVPL (QSV) runtime

      # Optional (compute / tooling):
      intel-compute-runtime  # OpenCL (NEO) + Level Zero for Arc/Xe
      # NOTE: 'intel-ocl' also exists as a legacy package; not recommended for Arc/Xe.
      # libvdpau-va-gl       # Only if you must run VDPAU-only apps
    ];
  };

  environment.sessionVariables = {
    LIBVA_DRIVER_NAME = "iHD";     # Prefer the modern iHD backend
    # VDPAU_DRIVER = "va_gl";      # Only if using libvdpau-va-gl
  };


  # Configure keymap in X11
  services.xserver.xkb = {
    layout = "us";
    variant = "";
  };

  services.xserver.displayManager.sessionCommands = ''
    # Fix slow default mouse cursor speed.
    # Note: I have seen the xinput ID for the touchpad change between
    # reboots, so I need to grep the output from `xinput list` to
    # determine the correct ID.
    touchpad_id=$(xinput list | grep -i touchpad | head -1 | perl -nle 'print $1 if /id=(\d+)/')
    xinput set-prop $touchpad_id "libinput Accel Speed" 0.5
  '';

  # Note: This option is defined in `../../common/configuration.nix`.
  kmonad.device = "/dev/input/by-path/platform-i8042-serio-0-event-kbd";

  # Enable CUPS to print documents.
  services.printing.enable = true;

  # Enable sound with pipewire.
  services.pulseaudio.enable = false;
  security.rtkit.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    pulse.enable = true;
    # If you want to use JACK applications, uncomment this
    # jack.enable = true;
  };

  # Install/enable Steam (games store).
  programs.steam.enable = true;

  # Enable touchpad support (enabled default in most desktopManager).
  # services.libinput.enable = true;

  # Define a user account. Don't forget to set a password with ‘passwd’.
  users.users."benv" = {
    isNormalUser = true;
    description = "Ben";
    extraGroups = [ "networkmanager" "wheel" ];
    packages = with pkgs; [
    #  thunderbird
    ];
  };

  # Install firefox.
  programs.firefox.enable = true;

  # Allow unfree packages
  nixpkgs.config.allowUnfree = true;

  # List packages installed in system profile.
  # You can use https://search.nixos.org/ to find more packages (and options).
  environment.systemPackages = with pkgs; [
    git
    home-manager
    openvpn
    stow
    vim
  ];

  # Some programs need SUID wrappers, can be configured further or are
  # started in user sessions.
  # programs.mtr.enable = true;
  # programs.gnupg.agent = {
  #   enable = true;
  #   enableSSHSupport = true;
  # };

  # List services that you want to enable:

  # Enable the OpenSSH daemon.
  # services.openssh.enable = true;

  # Set up NordVPN via an OpenVPN service, because there is no
  # easy-to-use package/service for NordVPN in nixpkgs-25.11, and I
  # couldn't figure out how to use the NordVPN service that's
  # available in nixpkgs-unstable. Setting up NordVPN via OpenVPN was
  # a pain in the ass. I had to log into the NordVPN website, select a
  # specific VPN server, then click to download it's OpenVPN
  # configuration file (.ovpn). I also had to download "server
  # credentials" (i.e. a separate username/password pair) and save
  # them to `/etc/openvpn/nord-creds.txt`.
  #
  # Then, when I was testing the VPN, I discovered it had an "IPv6
  # leak", which I fixed by fully disabling IPv6 in my configuration
  # (see below).
  services.openvpn.servers = {
    nordvpn-ca2173 = {
      config = ''
         config /etc/openvpn/ca2173.nordvpn.com.tcp_2.6.ovpn
         auth-user-pass /etc/openvpn/nord-creds.txt
      '';
      autoStart = false;       # enable VPN by default?
      updateResolvConf = true; # route DNS requests through VPN?
    };
  };

  # The OpenVPN setup above has an "IPv6 leak". That
  # can probably be fixed by changing settings in the `.ovpn`
  # config file, but I feel it's simpler/safer to just
  # disable IPv6 altogether.
  #
  # I discovered there was an IPv6 leak while testing the OpenVPN
  # setup. The geographic location and IPv4 address reported by `curl
  # ipinfo.io` changed as expected when enabling/disabling the VPN,
  # but the IPv6 address returned by `curl ifconfig.me` remained the
  # same regardless of whether the VPN was enabled/disabled.
  boot.kernelParams = [ "ipv6.disable=1" ];
  networking.enableIPv6 = false;

  # Open ports in the firewall.
  # networking.firewall.allowedTCPPorts = [ ... ];
  # networking.firewall.allowedUDPPorts = [ ... ];
  # Or disable the firewall altogether.
  # networking.firewall.enable = false;

  # Copy the NixOS configuration file and link it from the resulting system
  # (/run/current-system/configuration.nix). This is useful in case you
  # accidentally delete configuration.nix.
  # system.copySystemConfiguration = true;

  # This option defines the first version of NixOS you have installed on this particular machine,
  # and is used to maintain compatibility with application data (e.g. databases) created on older NixOS versions.
  #
  # Most users should NEVER change this value after the initial install, for any reason,
  # even if you've upgraded your system to a new NixOS release.
  #
  # This value does NOT affect the Nixpkgs version your packages and OS are pulled from,
  # so changing it will NOT upgrade your system - see https://nixos.org/manual/nixos/stable/#sec-upgrading for how
  # to actually do that.
  #
  # This value being lower than the current NixOS release does NOT mean your system is
  # out of date, out of support, or vulnerable.
  #
  # Do NOT change this value unless you have manually inspected all the changes it would make to your configuration,
  # and migrated your data accordingly.
  #
  # For more information, see `man configuration.nix` or https://nixos.org/manual/nixos/stable/options#opt-system.stateVersion .
  system.stateVersion = "26.05"; # Did you read the comment?

}
