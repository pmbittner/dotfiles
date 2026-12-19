{ ... }:
{
  # Needed for both X11 and Wayland sessions.
  services.xserver.videoDrivers = [ "nvidia" ];

  hardware = {
    graphics.enable = true;

    nvidia = {
      open = true;

      # Required by Wayland compositors
      modesetting.enable = true;

      # Suspend/resume (S3) support. Without it, the nvidia_drm driver does not
      # re-apply its modeset after a wake from sleep, so the compositor's scanout
      # is stuck on a flat grey/last frame with a frozen cursor, and only a hard
      # reset helps.
      #
      # The open kernel module (>= 595) saves and restores video memory through
      # the kernel's suspend notifiers instead of the nvidia-sleep.sh systemd
      # services (the /proc/driver/nvidia/suspend path). With `enable = true`,
      # the nixpkgs nvidia module (nixos-26.05) skips those services and sets the
      # matching module parameters (NVreg_UseKernelSuspendNotifiers=1 plus
      # NVreg_PreserveVideoMemoryAllocations=1, the two Arch's open-module
      # default also ships). `kernelSuspendNotifier` is already the right default
      # here (true when open and driver >= 595), so there is nothing to set
      # explicitly.
      powerManagement.enable = true;
    };
  };
}
