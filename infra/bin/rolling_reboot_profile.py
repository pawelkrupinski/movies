"""This fleet, as fleetkit's rolling reboot needs it: k3s (monitoring-1 is its only server and the monitoring host,
k3s-worker-1 its agent) and mongod (mongo-1), root at `fleet.publicAddress`, no VPN and no jump host. infra/bin/rolling-reboot
passes this file as the profile; rolling_reboot is the package infra/version-dashboard pins."""
from rolling_reboot import roles
from rolling_reboot.profiles import DatabaseLastFleet, Definition

# WHAT A MONGOD REBOOT MUST GIVE BACK: the web tier's read-model change streams. Each web pod holds one per collection;
# mongod's shutdown ends them (error 11600) and the app reopens them, so mongo-1's turn waits for every web target to
# report every stream live in a scrape since it came back.
WEB_STREAMS = roles.MetricHolds("the web read model's change streams", "kinowo_web_readmodel_stream_live",
                                cover='up{job="kinowo-web"}', show=("instance", "collection"))

PROFILE = DatabaseLastFleet(Definition(
    name="movies",
    ssh_user="root",
    lock_name="rolling-reboot-movies.lock",
    address_option="cfg.fleet.publicAddress",
    # NO DRAIN MAY TAKE A COUNTRY'S SITE DOWN (the owner's downtime policy): a node holding every pod of a must-serve
    # Deployment is refused, unless its outage is accepted below.
    adapters=(roles.K3s(label="kinowo.net/environment=", namespaces=("kinowo", "filmowo"), must_serve=("Deployment kinowo/web-*",)),
              roles.MongoDB(holds=(WEB_STREAMS,)), roles.Prometheus(), roles.InFlightWork()),
    expected_alerts=("HostRecentlyRebooted",),
    accepted_outages={
        "k3s-worker-1": "owner 2026-11-18/2026-12-30: ~2 min of every country's site down (k3s-worker-1's drain takes "
                        "every web-* pod), second node declined"}))
