{ config, ... }:
let

  hass-port = 8123;
  z2m-port = 8091;
  homekitUdp = 5353;
  homekitTcp = 21064;
  confdir = "/var/lib/homeassistant-docker";

in

{

  services.mosquitto.enable = true;

  networking.firewall.allowedTCPPorts = [
    hass-port
    z2m-port
    homekitTcp
  ];

  networking.firewall.allowedUDPPorts = [
    homekitUdp
  ];

  services.zigbee2mqtt = {
    enable = true;
    settings = {
      permit_join = true;
      serial.port = "/dev/ttyUSB0";
      serial.adapter = "zstack"; # https://github.com/Koenkk/zigbee2mqtt/discussions/24364
      frontend = {
        port = z2m-port;
        # url = "http://zigbee.onigiri.lan";
      };
      availability.enabled = true;
      # HA now runs as an OCI container (not services.home-assistant), so this
      # can no longer be gated on config.services.home-assistant.enable — that
      # is always false here, which disabled MQTT discovery and broke
      # device-trigger automations (e.g. "Hue Switch").
      homeassistant = {
        enabled = true;
        # discovery_topic = "homeassistant";
        # status_topic = "hass/status";
        # legacy_entity_attributes = true;
        # legacy_triggers = true;
      };
      # advanced.log_level = "debug";
    };
  };

  # https://nixos.wiki/wiki/Home_Assistant#OCI_container
  # https://github.com/Mic92/stockholm/blob/71a39e3cad64593bb6dcb8f66a085d27c3846f6f/krebs/2configs/shack/glados/default.nix
  virtualisation.oci-containers = {
    backend = "podman";
    containers."homeassistant" = {
      volumes = [ "${confdir}:/config" ];
      environment.TZ = "Asia/Tokyo";
      image = "ghcr.io/home-assistant/home-assistant:stable"; # Warning: if the tag does not change, the image will not be updated
      extraOptions = [
        "--network=host"
        # "--device=/dev/ttyACM0:/dev/ttyACM0" # Example, change this to match your own hardware
      ];
      ports = map toString [
        homekitTcp
        homekitUdp
      ];
    };
  };
  systemd.tmpfiles.rules = [
    "d ${confdir} 0770 root root - -"
  ];
}
