{
  sops.defaultSopsFile = ../secrets/common.yaml;
  # Post-quantum (ML-KEM-768 + X25519) host identity, generated on each host
  # with `age-keygen -pq`. The ssh host key remains a classical identity for
  # SSH, while every sops secret is encrypted to PQ age recipients only.
  sops.age.keyFile = "/var/lib/sops-nix/key-pq.txt";
}
