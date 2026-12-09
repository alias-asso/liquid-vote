(lang dune 3.23)

(name liquid-vote)

(generate_opam_files true)

(source
 (github alias-asso/liquid-vote))

(authors "William Hergès <me@anhgelus.world>")

(maintainers "ALIAS <contact@alias-asso.fr>")

(license AGPL-3.0-only)

; (documentation https://url/to/documentation)

(package
 (name liquid-vote)
 (synopsis "Voting plateform used by ALIAS")
 (description "Plateform behind the liquid democracy used by ALIAS")
 (depends ocaml argon2 mirage-crypto-rng mldsa bitstring ppx_bitstring)
 (tags
  ("democracy" "vote" "liquid democracy")))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
