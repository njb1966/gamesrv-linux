# Gitea SSH Setup Guide

## Server Details

| Setting | Value |
|---|---|
| Gitea Web UI | http://git.mini.lan (port 3000) |
| SSH Host | 192.168.0.41 |
| SSH Port | 2222 |
| SSH User | git |
| SSH Key | ~/.ssh/id_ed25519 (registered as "debian12") |

## SSH Config Entry

Add to `~/.ssh/config`:

```
Host git.mini.lan
    HostName 192.168.0.41
    Port 2222
    User git
    IdentityFile ~/.ssh/id_ed25519
```

## Clone URLs

With the SSH config entry above, use the short form:

```bash
git clone git@git.mini.lan:nick/<repo-name>.git
```

Without the config entry, use the full form:

```bash
git clone ssh://git@192.168.0.41:2222/nick/<repo-name>.git
```

## Adding a New Repo to Gitea

### 1. Create the repo in Gitea

- Go to http://git.mini.lan → **+** → **New Repository**
- Name it, optionally add a description
- **Do NOT** initialize with README, .gitignore, or license (if pushing an existing project)

### 2. Push an existing local project

```bash
cd /path/to/your/project
git init
git add .
git commit -m "Initial commit"
git remote add origin git@git.mini.lan:nick/<repo-name>.git
git push -u origin main
```

### 3. Switch an existing repo from HTTP to SSH

```bash
git remote set-url origin git@git.mini.lan:nick/<repo-name>.git
```

## Test the Connection

```bash
ssh -T git@git.mini.lan
```

Expected output:

```
Hi there, nick! You've successfully authenticated with the key named debian12,
but Gitea does not provide shell access.
```

## Troubleshooting

| Problem | Fix |
|---|---|
| `Permission denied (publickey)` | Ensure `~/.ssh/id_ed25519.pub` is added in Gitea → Settings → SSH Keys |
| `Connection refused` on port 2222 | Check Gitea container is running: `docker ps \| grep gitea` |
| `~/.ssh/config` ignored | Ensure it's owned by you: `sudo chown nick:nick ~/.ssh/config` and permissions are `chmod 600 ~/.ssh/config` |
| Push rejected / wrong remote | Verify remote: `git remote -v` — should show `git@git.mini.lan:nick/<repo>.git` |
| Key not offered | Run `ssh -vT git@git.mini.lan` to see which keys SSH tries |
