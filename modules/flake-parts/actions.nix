# CI workflow definition using actions.nix
{
  inputs,
  self,
  lib,
  ...
}:
let
  # Platform mappings: Nix system -> GitHub runner
  platforms = {
    x86_64-linux.os = "ubuntu-24.04";
    aarch64-linux.os = "ubuntu-22.04-arm";
  };

  # Build matrix entry from configuration (autodiscovery)
  # Returns data in the exact shape needed for GitHub Actions matrix
  mkHostInfo =
    kind: name: cfg:
    let
      platform = cfg.pkgs.stdenv.hostPlatform.system;
      platformInfo = platforms.${platform} or null;
    in
    lib.optionalAttrs (platformInfo != null) {
      inherit name;
      hostPlatform = platform;
      runsOn = platformInfo.os;
      attr =
        if kind == "nixos" then
          "nixosConfigurations.${name}.config.system.build.toplevel"
        else if kind == "droid" then
          "nixOnDroidConfigurations.${name}.activationPackage"
        else
          "homeConfigurations.${name}.activationPackage";
    };

  # Autodiscover all hosts and filter out unsupported platforms
  nixosHosts = lib.filter (h: h != { }) (
    lib.mapAttrsToList (mkHostInfo "nixos") (self.nixosConfigurations or { })
  );
  homeHosts = lib.filter (h: h != { }) (
    lib.mapAttrsToList (mkHostInfo "home") (self.homeConfigurations or { })
  );

  droidHosts = lib.filter (h: h != { }) (
    lib.mapAttrsToList (mkHostInfo "droid") (self.nixOnDroidConfigurations or { })
  );

  # GitHub Actions references - all versions consolidated here for Renovate
  actions = {
    alls-green = "re-actors/alls-green@b5b5b37504aa4183270bd3d855c52a67f212be35"; # v1.3.0
    automerge = "peter-evans/enable-pull-request-automerge@a660677d5469627102a1c1e11409dd063606628d"; # v3.0.0
    cachix = "cachix/cachix-action@982fc1dcbd6f7b2fc2fffb14df5755bd482f4a1d"; # v18
    checkout = "actions/checkout@3d3c42e5aac5ba805825da76410c181273ba90b1"; # v7.0.1
    hestia = "Mic92/hestia@dfed9ced335d28978ba74e513939a10db1f71025"; # v3.1.0
    nothing-but-nix = "wimpysworld/nothing-but-nix@b2574ec1cf1462bee0a34de0fb6ff11ad3c43cb2"; # v12
    install-nix-action = "cachix/install-nix-action@382a9ed9481c7c1f94f68b72ef105b3417c73877"; # v32.1.0
  };

  # Reusable step definitions
  steps = {
    nothing-but-nix = {
      uses = actions.nothing-but-nix;
    };

    checkout = {
      uses = actions.checkout;
      "with".persist-credentials = false;
    };

    # nix-fast-build evaluates git metadata, including revCount, which is not
    # available in checkout's default shallow clone.
    checkoutFullHistory = steps.checkout // {
      "with" = steps.checkout."with" // {
        fetch-depth = 0;
      };
    };

    nixInstaller = {
      uses = actions.install-nix-action;
    };

    hestia = {
      uses = actions.hestia;
      "with" = {
        upstream-cache-filter = true;
        upstream-cache-key-names = "cache.nixos.org-1 nix-community.cachix.org-1 nix-on-droid.cachix.org-1 noctalia.cachix.org-1 niri.cachix.org-1 bbigras-nix-config.cachix.org-1";
      };
    };

    cachix = {
      uses = actions.cachix;
      "with" = {
        name = "bbigras-nix-config";
        authToken = "\${{ secrets.CACHIX_AUTH_TOKEN }}";
        extraPullNames = "nix-community,nix-on-droid,noctalia,niri";
      };
    };

    nix-fast-build = flakeAttr: {
      name = "nix-fast-build";
      run = "nix run '${flakeRef}#nix-fast-build' -- --no-nom --skip-cached --retries=3 --impure --option accept-flake-config true --flake='${flakeRef}#${flakeAttr}'";
    };
  };

  # Common setup steps. nix-fast-build needs the full Git history, while
  # ordinary flake checks can retain checkout's shallow default.
  setupSteps = checkoutStep: [
    steps.nothing-but-nix
    checkoutStep
    steps.nixInstaller
    steps.hestia
    steps.cachix
  ];

  # Platforms to run flake check/show on (derived from all hosts)
  checkPlatforms =
    let
      allHosts = nixosHosts ++ homeHosts ++ droidHosts;
      hostPlatforms = lib.unique (map (h: h.hostPlatform) allHosts);
    in
    map (p: {
      platform = p;
      inherit (platforms.${p}) os;
    }) hostPlatforms;

  flakeRef = "git+file:.";
in
{
  imports = [ inputs.actions-nix.flakeModules.default ];

  flake.actions-nix = {
    pre-commit.enable = true;

    defaultValues.jobs = {
      timeout-minutes = 60;
      runs-on = "ubuntu-24.04";
    };

    workflows = {
      ".github/workflows/ci.yaml" = {
        name = "ci";

        on = {
          push.branches = [
            "master"
            "try"
          ];
          pull_request = { };
          workflow_dispatch = { };
        };

        concurrency = {
          group = "ci-\${{ github.head_ref || github.ref_name }}";
          cancel-in-progress = "\${{ github.event_name == 'pull_request' }}";
        };

        # Minimal permissions for security - this workflow only needs to read code
        permissions = { };

        jobs = {
          lock-consistency = {
            steps = [
              steps.checkout
              steps.nixInstaller
              {
                name = "Check flake.lock matches flake.nix";
                run = "nix flake metadata --no-update-lock-file > /dev/null";
              }
            ];
          };

          # Flake check on all platforms
          flake-check = {
            name = "flake check (\${{ matrix.systems.platform }})";
            environment = "ci";
            strategy.matrix.systems = checkPlatforms;
            runs-on = "\${{ matrix.systems.os }}";
            steps = setupSteps steps.checkout ++ [
              {
                name = "nix flake check";
                run = "nix flake check --impure '${flakeRef}'";
              }
              {
                name = "nix flake show";
                run = "nix flake show --impure '${flakeRef}'";
              }
            ];
          };

          # Build hosts directly (NixOS + home-manager on any platform)
          build = {
            name = "\${{ matrix.attrs.name }} (\${{ matrix.attrs.hostPlatform }})";
            environment = "ci";
            strategy = {
              fail-fast = false;
              matrix.attrs = nixosHosts ++ homeHosts ++ droidHosts;
            };
            runs-on = "\${{ matrix.attrs.runsOn }}";
            timeout-minutes = 120;
            steps = setupSteps steps.checkoutFullHistory ++ [
              (steps.nix-fast-build "\${{ matrix.attrs.attr }}")
            ];
          };

          # Final check job - aggregates all results
          check = {
            runs-on = "ubuntu-24.04";
            needs = [
              "flake-check"
              "build"
              "lock-consistency"
            ];
            "if" = "always()";
            steps = [
              {
                uses = actions.alls-green;
                "with" = {
                  jobs = "\${{ toJSON(needs) }}";
                };
              }
            ];
          };
        };
      };

      # Isolate nix-fast-build's cache-download behaviour on the host that
      # timed out after a lock-file update.  This is dispatch-only: do not make
      # it part of the required CI path unless it wins reliably.
      ".github/workflows/nix-fast-build-trial.yaml" = {
        name = "nix-fast-build-trial";

        on.workflow_dispatch = { };

        permissions = { };

        jobs.laptop = {
          name = "laptop (x86_64-linux)";
          environment = "ci";
          runs-on = "ubuntu-24.04";
          timeout-minutes = 120;
          steps = setupSteps steps.checkoutFullHistory ++ [
            {
              name = "nix-fast-build (skip cached)";
              run = ''
                started_at="$(date +%s)"
                trap 'printf "nix-fast-build elapsed_seconds=%s\\n" "$(( $(date +%s) - started_at ))"' EXIT
                nix run '${flakeRef}#nix-fast-build' -- --no-nom --skip-cached --retries=3 --option accept-flake-config true --flake='${flakeRef}#nixosConfigurations.laptop.config.system.build.toplevel'
              '';
            }
          ];
        };
      };

      # Regenerate workflows for Renovate PRs or manual trigger
      ".github/workflows/regenerate-workflows.yaml" = {
        name = "regenerate-workflows";

        on = {
          pull_request.paths = [
            "modules/flake-parts/actions.nix"
            "flake.lock"
            "flake.nix"
          ];
          workflow_dispatch = { };
        };

        permissions = {
          contents = "write";
          pull-requests = "write";
        };

        jobs.regenerate = {
          runs-on = "ubuntu-24.04";
          environment = "renovate";
          # Only run for Renovate PRs or manual dispatch
          "if" = "(github.actor == 'renovate[bot]' && github.event.pull_request.head.repo.full_name == github.repository) || github.event_name == 'workflow_dispatch'";
          steps = [
            (
              steps.checkout
              // {
                "with" = {
                  ref = "\${{ github.head_ref || github.ref_name }}";
                  token = "\${{ secrets.PAT }}";
                  fetch-depth = 2;
                };
              }
            )
            steps.nixInstaller
            steps.hestia
            steps.cachix
            {
              name = "Update Hermes lock file";
              "if" = "github.event_name == 'pull_request' && startsWith(github.head_ref, 'renovate/nousresearch-hermes-agent-')";
              run = "nix flake update hermes-agent";
            }
            {
              name = "Regenerate workflows";
              run = "nix run .#render-workflows";
            }
            {
              name = "Amend commit with generated files";
              run = ''
                git config user.name "github[bot]"
                git config user.email "noreply@github.com"
                git add flake.lock .github/workflows/
                git diff --staged --quiet || git commit --amend --no-edit
                git push --force-with-lease
              '';
            }
            {
              uses = actions.automerge;
              "if" = "github.event_name == 'pull_request' && !startsWith(github.head_ref, 'renovate/nousresearch-hermes-agent-')";
              "with" = {
                token = "\${{ secrets.PAT }}";
                pull-request-number = "\${{ github.event.pull_request.number }}";
                merge-method = "rebase";
              };
            }
          ];
        };
      };
    };
  };
}
