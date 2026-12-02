# Deploying wrestle620.com

## How it's set up

```
visitor → wrestle620.com (Cloudflare: DNS + HTTPS)
        → Cloudflare Tunnel
        → DigitalOcean Droplet "wrestle620" (Ubuntu 24.04, 2 GB)
        → Docker: app container (Shiny, port 3838) + tunnel container (cloudflared)
```

- **Domain**: registered at Cloudflare. DNS for `wrestle620.com` is created by the
  tunnel's public hostname route -- don't edit it by hand.
- **Tunnel**: Cloudflare dashboard → Zero Trust → Networks → Tunnels → `wrestle620`.
  Its routes send `wrestle620.com` and `www.wrestle620.com` to `http://app:3838`.
- **Server**: DigitalOcean Droplet `wrestle620`. The firewall allows SSH only; the
  tunnel connects outward, so no web ports are open. SSH is key-only.
- **On the server**: the repo is cloned at `/opt/wrestle620`. `.env` there holds
  `TUNNEL_TOKEN` (root-only, never committed). Both containers restart on their
  own after a crash or reboot.
- **SSH**: `ssh wrestle620` works from the Mac that has the key
  (`~/.ssh/id_ed25519`) and this entry in `~/.ssh/config`:

  ```
  Host wrestle620
    HostName <droplet public IP>
    User root
    IdentityFile ~/.ssh/id_ed25519
  ```

  The IP is on the Droplet's page in DigitalOcean. Keep it out of this repo --
  the tunnel keeps it private.

## Update the live site

1. Make changes and check them locally in RStudio.
2. If the data changed, rebuild the app data and commit it -- the server uses the
   committed `data/app_tables.rds`; it doesn't run the `data-raw/` pipeline:
   ```
   Rscript data-raw/01_read_reference_xlsx.R   # if a reference xlsx changed
   Rscript data-raw/02_prep_app_data.R
   ```
3. Commit and push to `main`.
4. Run `./deploy.sh`. It pulls, rebuilds, restarts and checks the site.
   A code- or data-only change takes about a minute. Visitors on the
   site at that moment see a brief disconnect.

## Adding or updating R packages

The image installs the versions pinned in `renv.lock` (app packages only;
renv is not activated for the project). After adding a package the app uses,
or updating ones you want deployed, regenerate it with the full list of packages
the app loads:

```r
renv::snapshot(
  lockfile = "renv.lock", prompt = FALSE, force = TRUE,
  packages = c("shiny", "bslib", "shinyWidgets", "DT", "plotly", "dplyr", "tidyr",
               "stringr", "hms", "conflicted", "bsicons", "fontawesome", "gt",
               "htmltools")
)
```

Then commit, push and deploy; that rebuild reinstalls packages and takes a few
minutes. To test the image locally first: `docker build -t ncaa-wrestling .` and
`docker run --rm -p 3838:3838 ncaa-wrestling` → http://localhost:3838.

## Checking on it

```
ssh wrestle620 'cd /opt/wrestle620 && docker compose ps'              # status
ssh wrestle620 'cd /opt/wrestle620 && docker compose logs --tail 50 app'     # app logs
ssh wrestle620 'cd /opt/wrestle620 && docker compose logs --tail 50 tunnel'  # tunnel logs
ssh wrestle620 'cd /opt/wrestle620 && docker compose restart app'     # restart app
```

The server installs security updates automatically. Reboot it occasionally
(DigitalOcean console, or `ssh wrestle620 reboot`); the containers come back
up on their own.

## If something breaks

- **Site down, tunnel logs show errors**: check the tunnel's status in the
  Cloudflare dashboard; `docker compose restart tunnel`.
- **Site loads but shows an error**: read the app logs. Usually a code or data
  problem -- reproduce locally, fix, push, deploy.
- **Roll back**: on the server, `git checkout <good commit>` then
  `docker compose up -d --build`; run `git checkout main` before the next deploy.
- **Tunnel token leaked**: in the Cloudflare tunnel's settings, refresh the token,
  put the new one in `/opt/wrestle620/.env`, then `docker compose up -d`.
