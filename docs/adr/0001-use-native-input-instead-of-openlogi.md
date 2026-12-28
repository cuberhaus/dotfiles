# ADR 0001: Use native input instead of OpenLogi

Accepted on 2026-12-28.

## Context

After a USB hub reconnected, left-click stopped working on both the Logitech
mouse and the built-in touchpad across GNOME Activities and applications.
Pointer movement and right-click still worked. Stopping the OpenLogi 0.9.0
agent restored left-click on both devices. Clicks still worked after restarting
the agent, so the exact cause remains unconfirmed.

## Decision

Use GNOME's native input handling. The `ubuntu` and `work` profiles no longer
install OpenLogi or enable its agent, and Stow no longer manages its settings.

## Consequences

We give up OpenLogi's custom gestures and button mappings rather than risk
losing basic input across the desktop. Rerunning bootstrap will not reinstall
the agent or remove an existing installation.

On a machine that still has OpenLogi, stop the agent and remove the package once:

```sh
systemctl --user disable --now openlogi-agent.service
sudo apt-get purge openlogi
```
