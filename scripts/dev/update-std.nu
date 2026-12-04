# Régénère les .bin de la librairie standard (configs/std/*.ty -> configs/bin/.std_*.bin),
# puis (optionnellement) recompile et déploie le binaire via deploy.nu.
#
# Usage:
#   nu scripts/dev/update-std.nu            # régénère les .bin seulement
#   nu scripts/dev/update-std.nu --deploy   # régénère, puis lance deploy.nu
#   nu scripts/dev/update-std.nu --cases    # régénère, puis rejoue `typr case run`

def main [
    --deploy (-d)  # lance scripts/dev/deploy.nu après la régénération
    --cases (-c)   # rejoue les cas (typr case run) après la régénération
] {
    # `typr std` doit être lancé depuis la racine du dépôt.
    cd ($env.FILE_PWD | path join ../.. | path expand)

    print "==> Régénération des .bin de la std (typr std)"
    let res = (do { ^cargo run -q -p typr-cli -- std } | complete)
    print $res.stdout
    if ($res.stderr | str trim | is-not-empty) { print -e $res.stderr }

    if $res.exit_code != 0 {
        error make { msg: $"typr std a échoué \(code ($res.exit_code)\)" }
    }
    # Un .ty qui ne parse pas est ignoré sans faire échouer la commande.
    if ($res.stdout + $res.stderr | str contains "SKIPPED") {
        error make { msg: "Des fichiers de la std ont été ignorés (SKIPPED) : les .bin sont incomplets." }
    }

    print "==> Fichiers modifiés"
    ^git status --short -- crates/typr-cli/configs/std crates/typr-core/configs/bin

    if $cases {
        print "==> Replay des cas"
        ^cargo run -q -p typr-cli -- case run
    }

    if $deploy {
        print "==> Déploiement"
        nu scripts/dev/deploy.nu
    }
}
