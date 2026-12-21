# Block-producing node on the public Leios testnet (network magic 164).
#
# The node runs from the prebuilt cardano-node-leios container image; the
# observability stack (Prometheus, Loki, Grafana, Alloy) runs as NixOS services
# on the host. The working directory at /data/leios-testnet holds the upstream
# config snapshot (./pin-config.sh) plus chain DB / keys.
#
# Bring-up assumed already done by hand: genesis + config snapshot pinned
# under /data/leios-testnet, stake pool registered, keys (KES/VRF/op-cert)
# in /data/leios-testnet/keys/.
{
  config,
  pkgs,
  lib,
  inputs,
  ...
}:
let
  workingDir = "/data/leios-testnet";

  nodePort = 3010;
  metricsPort = 12798;
  grafanaPort = 3000;
  prometheusPort = 9090;
  lokiPort = 3100;

  # Instance label shared by Prometheus metrics and Loki logs.
  instance = config.networking.hostName;

  nodeImage = "ghcr.io/input-output-hk/ouroboros-leios/cardano-node-leios:rc-2026w51a";

  # Derived from modules/user.nix so the node container matches the host
  # user that owns /data/leios-testnet.
  userCfg = config.users.users.${config.user.name};
  uid = userCfg.uid;
  gid = config.users.groups.${userCfg.group}.gid;

in
{
  # TCP congestion control configuration as suggested by karl
  boot.kernel.sysctl = {
    "net.ipv4.tcp_congestion_control" = "bbr";
    "net.ipv4.tcp_slow_start_after_idle" = 0;
  };

  imports = [ inputs.metsuke.nixosModules.metsuke ];

  networking.firewall.allowedTCPPorts = [
    nodePort
    grafanaPort
  ];

  # --- Block-producing node ------------------------------------------------
  #
  # cardano-node-leios image ships the statically-linked cardano-node +
  # cardano-cli binaries (no entrypoint script). We invoke cardano-node directly
  # with the KES/VRF/op-cert flags so the same image serves as a producer. The
  # config snapshot under /data/leios-testnet is whatever upstream
  # ./pin-config.sh produced — we don't re-stage it here.
  #
  # --network=host so node-to-node on :3010 binds directly without docker
  # NAT, and so the in-container Prometheus endpoint (127.0.0.1:12798,
  # hardcoded in config.json) is reachable by Alloy on the host.
  virtualisation.oci-containers.backend = "docker";
  virtualisation.oci-containers.containers.leios-bp = {
    image = nodeImage;
    user = "${toString uid}:${toString gid}";
    extraOptions = [
      "--network=host"
      "--workdir=/data"
      # For LSM ledger that requires uring
      "--security-opt=seccomp=unconfined"
    ];
    volumes = [ "${workingDir}:/data" ];
    entrypoint = "cardano-node";
    cmd = [
      "run"
    ]
    ++ lib.cli.toGNUCommandLine { } {
      config = "/data/config/config.json";
      topology = "/data/config/topology.json";
      database-path = "/data/db";
      socket-path = "/data/node.socket";
      host-addr = "0.0.0.0";
      port = nodePort;
      shelley-kes-key = "/data/keys/kes.skey";
      shelley-vrf-key = "/data/keys/vrf.skey";
      shelley-bls-key = "/data/keys/bls-keys.json";
      shelley-operational-certificate = "/data/keys/opcert.cert";
    };
  };

  # --- Metsuke telemetry agent ---------------------------------------------
  #
  # Ships node metrics and Leios trace lines to the MusashiNet rewards
  # program, signed with the pool's Leios (BLS) key so the cold key never
  # touches this host. pool_id and upload_url come from the rewards program
  # onboarding (the metsuke server's root page) — the placeholders below must
  # be replaced before this is deployed. Everything left unset uses the
  # defaults shipped in the metsuke crate (scrape/upload cadence, spool under
  # /var/lib/metsuke, SNTP via time.cloudflare.com).
  services.metsuke = {
    enable = true;
    signingKeyFile = "${workingDir}/keys/bls.skey";
    settings = {
      pool_id = "pool1qrk3v8qsuzpwmr38mf5q3z4rmsxmg979hlx0yahhe2je5qdpshc";
      metrics_url = "http://127.0.0.1:${toString metricsPort}/metrics";
      upload_url = "https://metsuke-leios.play.dev.cardano.org/v1/submit";
      # Trace-line collection: the node container logs to journald via the
      # docker unit; this grants the agent the systemd-journal group, same as
      # Alloy below. Namespace selection uses the crate's Leios defaults
      # (forging, voting and diffusion traces).
      log.journal_unit = "docker-leios-bp.service";
    };
  };

  # --- Observability stack ------------------------------------------
  #
  # Mirrors ouroboros-leios/demo/extras/x-ray + testnet/run.sh, each process as its own
  # NixOS service. State lives under the NixOS defaults
  # (/var/lib/{prometheus2,loki,private/alloy,grafana}); the upstream
  # /data/leios-testnet/{prometheus,loki,alloy,grafana} dirs from the
  # original process-compose run are no longer used and can be removed.

  services.prometheus = {
    enable = true;
    listenAddress = "127.0.0.1";
    port = prometheusPort;
    # Alloy pushes via remote_write; no local scrape jobs.
    extraFlags = [ "--web.enable-remote-write-receiver" ];
  };

  services.loki = {
    enable = true;
    configuration = {
      auth_enabled = false;
      server = {
        http_listen_port = lokiPort;
        log_level = "info";
        grpc_server_max_send_msg_size = 16777216;
        grpc_server_max_recv_msg_size = 16777216;
      };
      common = {
        ring = {
          instance_addr = "127.0.0.1";
          kvstore.store = "inmemory";
        };
        replication_factor = 1;
        path_prefix = "/var/lib/loki";
      };
      limits_config = {
        allow_structured_metadata = true;
        volume_enabled = true;
        max_streams_per_user = 100000;
      };
      schema_config.configs = [
        {
          from = "2020-05-15";
          store = "tsdb";
          object_store = "filesystem";
          schema = "v13";
          index = {
            prefix = "index_";
            period = "24h";
          };
        }
      ];
      storage_config = {
        tsdb_shipper = {
          active_index_directory = "/var/lib/loki/index";
          cache_location = "/var/lib/loki/index_cache";
        };
        filesystem.directory = "/var/lib/loki/chunks";
      };
      pattern_ingester.enabled = true;
    };
  };

  services.alloy = {
    enable = true;
    configPath = pkgs.writeText "config.alloy" ''
      prometheus.remote_write "prometheus" {
        endpoint {
          url = "http://127.0.0.1:${toString prometheusPort}/api/v1/write"
        }
      }

      // Labels follow the proto-/dozen-devnet convention (job, environment,
      // instance) that the shared cardano-leios-* dashboards select on. The
      // instance must equal the Loki instance label below: the dashboards
      // source $instance from Loki and use it in Prometheus queries.
      prometheus.scrape "cardano_node_exporter" {
        targets = [{
          "__address__" = "127.0.0.1:${toString metricsPort}",
          "job"         = "integrations/cardano-node",
          "environment" = "leios",
          "group"       = "leios-testnet",
          "instance"    = "${instance}",
          "alias"       = "node",
          "process"     = "Node",
        }]
        metrics_path    = "/metrics"
        scrape_timeout  = "1s"
        scrape_interval = "1s"
        forward_to = [prometheus.remote_write.prometheus.receiver]
      }

      // Counters Alloy derives from log lines (leios_logmetrics_*), exposed on
      // Alloy's own HTTP server. honor_labels keeps the pipeline-supplied
      // instance/voterId labels the voting dashboard selects on.
      prometheus.scrape "alloy_pipeline_metrics" {
        targets = [{
          "__address__" = "127.0.0.1:12345",
          "instance"    = "${instance}",
          "environment" = "leios",
          "group"       = "leios-testnet",
        }]
        honor_labels    = true
        scrape_timeout  = "1s"
        scrape_interval = "1s"
        forward_to = [prometheus.remote_write.prometheus.receiver]
      }

      loki.write "loki" {
        endpoint {
          url        = "http://127.0.0.1:${toString lokiPort}/loki/api/v1/push"
          batch_size = "2MB"
        }
      }

      // Front-end: the journal stands in for upstream's process-compose
      // unwrapping and routing stage. Each line's body is the raw node trace
      // JSON; service and instance are stamped here, everything downstream is
      // the shared upstream enrichment modules (./alloy-modules, copied from
      // ouroboros-leios demo/proto-devnet/config/alloy-modules).
      loki.source.journal "cardano_node_journal" {
        matches    = "_SYSTEMD_UNIT=docker-leios-bp.service"
        labels     = { job = "cardano-node", service = "cardano-node", instance = "${instance}" }
        forward_to = [mod.cardano_node_process.node.receiver]
      }

      import.file "mod" {
        filename = "${./alloy-modules}"
      }

      // Node chain as in proto-devnet:
      // cardano_node_process -> voting -> diffusion -> call-trace -> loki
      mod.cardano_node_process "node" {
        forward_to = [mod.leios_voting_process.vote.receiver]
      }

      mod.leios_voting_process "vote" {
        forward_to = [mod.leios_diffusion_process.diffusion.receiver]
      }

      mod.leios_diffusion_process "diffusion" {
        forward_to = [mod.call_trace_process.call.receiver]
      }

      mod.call_trace_process "call" {
        forward_to = [loki.write.loki.receiver]
      }
    '';
  };
  # Alloy reads cardano-node stdout via journald; needs the journal group
  # to escape the systemd-journal-gateway access restriction.
  systemd.services.alloy.serviceConfig.SupplementaryGroups = [ "systemd-journal" ];

  # Dashboards are provisioned from the working dir (see below). Seed it from
  # the dotfiles copy if missing, so deleting it re-initialises on next start.
  systemd.services.grafana-dashboards-seed = {
    description = "Seed Grafana dashboards in ${workingDir}";
    requiredBy = [ "grafana.service" ];
    before = [ "grafana.service" ];
    serviceConfig = {
      Type = "oneshot";
      User = config.user.name;
      Group = userCfg.group;
    };
    script = ''
      target=${workingDir}/grafana-dashboards
      if [ ! -e "$target" ]; then
        mkdir -p "$target"
        cp -r --no-preserve=mode ${./grafana-dashboards}/. "$target"
      fi
      # Editors may save with restrictive modes; grafana must be able to read.
      chmod -R a+rX "$target"
    '';
  };

  services.grafana = {
    enable = true;
    settings = {
      server = {
        http_addr = "0.0.0.0";
        http_port = grafanaPort;
        domain = "localhost";
      };
      "auth.anonymous" = {
        enabled = true;
        org_role = "Admin";
      };
      security = {
        admin_user = "admin";
        admin_password = "admin";
        # Encrypts secrets stored in Grafana's database (datasource
        # credentials, alerting contact points). This deployment has none —
        # both datasources are unauthenticated on localhost — so the historic
        # Grafana default is kept, which also avoids re-encrypting the
        # existing database.
        secret_key = "SW2YcwTIb9zpOOhoPsMm";
      };
      analytics = {
        reporting_enabled = false;
        check_for_updates = false;
        check_for_plugin_updates = false;
        feedback_links_enabled = false;
      };
    };
    provision = {
      enable = true;
      # Grafana can't change the uid of an existing datasource ("data source
      # not found"), so delete them by name first and re-create them below.
      # Both are unauthenticated and only referenced by uid, so re-creating
      # them on every start is harmless.
      datasources.settings.deleteDatasources = [
        {
          name = "Prometheus";
          orgId = 1;
        }
        {
          name = "Loki";
          orgId = 1;
        }
      ];
      datasources.settings.datasources = [
        # uids pinned to "mimir" / "loki" as in ouroboros-leios x-ray (matching
        # cardano-playground) so the shared dashboards resolve their datasources.
        {
          name = "Prometheus";
          uid = "mimir";
          type = "prometheus";
          access = "proxy";
          url = "http://127.0.0.1:${toString prometheusPort}";
          isDefault = true;
          # Match Alloy's 1s scrape, otherwise Grafana floors $__rate_interval
          # at 60s.
          jsonData.timeInterval = "1s";
        }
        {
          name = "Loki";
          uid = "loki";
          type = "loki";
          access = "proxy";
          url = "http://127.0.0.1:${toString lokiPort}";
          jsonData = {
            timeout = 60;
            maxLines = 1000;
          };
        }
      ];
      dashboards.settings.providers = [
        {
          name = "leios";
          orgId = 1;
          folder = "Leios";
          type = "file";
          disableDeletion = true;
          editable = true;
          # UI saves only go to grafana's DB; export the JSON back to the
          # dashboards dir to keep them, as a file change overwrites them.
          allowUiUpdates = true;
          # Read from the working dir instead of the nix store so dashboards
          # can be iterated on without a rebuild; Grafana rescans periodically.
          updateIntervalSeconds = 10;
          options.path = "${workingDir}/grafana-dashboards";
        }
      ];
    };
  };
}
