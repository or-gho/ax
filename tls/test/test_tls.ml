let cert_pem =
  {|-----BEGIN CERTIFICATE-----
MIIDCTCCAfGgAwIBAgIUSDBKS2vFk5/x1KIX/8cgSx3WsH0wDQYJKoZIhvcNAQEL
BQAwFDESMBAGA1UEAwwJbG9jYWxob3N0MB4XDTI2MTEzMDA5MTIwNVoXDTM2MTEy
NzA5MTIwNVowFDESMBAGA1UEAwwJbG9jYWxob3N0MIIBIjANBgkqhkiG9w0BAQEF
AAOCAQ8AMIIBCgKCAQEAoZBCvwBr+uh9/FHPR4IJg/9BUqahjLpmppyjbFId9LS8
KOShA+YhUbcL4Rck2rUuCLgzq4E//p2kCYgPAP6NfSPAWmdQG6/WIJbD3XZsKAxr
Fh+Ve+3TTA2vj9DQw3JGi6Dg8GszeomgFOl8LwSrQS2u6HdRKefJhV1SKDS62tLA
8U4hMNDwFSDfZ219rKxVQxG+NEtQVHfc2dyisVTkxsJ8B38xzSsMH9hik8wJ0Wqb
+8QY08eNfv3M8zOGjeTHxXD0xZs3iEnAiuRjqC+MwdZVJjMKLa+zeq9RpW8mdn3B
3URHIF3NjYrls1Ljmwu1lwqG4RVT+jy0n+P8tQTR2wIDAQABo1MwUTAdBgNVHQ4E
FgQUlHhEQdMXmRjB3nFT9RiYptMaW5gwHwYDVR0jBBgwFoAUlHhEQdMXmRjB3nFT
9RiYptMaW5gwDwYDVR0TAQH/BAUwAwEB/zANBgkqhkiG9w0BAQsFAAOCAQEAOMSh
2QSCH8pdGZnDOd83FsuU43wNBMx1AR2L3ihvqYo/dYtiNHgA8XlLhYJT75jMqtiv
BaXOPrCNgudruzDdDhAN60gHuAAe6RTWhUwmcGBrFdZnKiFoxlbYdXOVFwawNX7e
CySZ2NMOU+hyv2TWW/qSHDVXrdxoY8zsdKQ408th/DMDkb0YqrgQc4OwW//MT+yj
TClKmus3Aa59Zmd0k2iEYaySvNPCY6eu7s5AzNjs1nIAx8jJ/H7ezRu99DN59Zan
VGU3XhLukBUzmwui0xeX4o2SYpNrCpV3mSyFDK5RgAgG4/YAp9ebZmK2QX5GSERK
uQO7eCbRP3A8a7mIoQ==
-----END CERTIFICATE-----|}
;;

let key_pem =
  {|-----BEGIN PRIVATE KEY-----
MIIEvQIBADANBgkqhkiG9w0BAQEFAASCBKcwggSjAgEAAoIBAQChkEK/AGv66H38
Uc9HggmD/0FSpqGMumamnKNsUh30tLwo5KED5iFRtwvhFyTatS4IuDOrgT/+naQJ
iA8A/o19I8BaZ1Abr9YglsPddmwoDGsWH5V77dNMDa+P0NDDckaLoODwazN6iaAU
6XwvBKtBLa7od1Ep58mFXVIoNLra0sDxTiEw0PAVIN9nbX2srFVDEb40S1BUd9zZ
3KKxVOTGwnwHfzHNKwwf2GKTzAnRapv7xBjTx41+/czzM4aN5MfFcPTFmzeIScCK
5GOoL4zB1lUmMwotr7N6r1GlbyZ2fcHdREcgXc2NiuWzUuObC7WXCobhFVP6PLSf
4/y1BNHbAgMBAAECggEABJbJ5o33AzX2WiPivNe7OHYYH2ZfQVWME+BwHeQJOMmn
bIvt7OPs/1qxKjATmmi6CYJd6Vmu/SbyIVktf+w7DZpl3MuBcX/hl6RgpNo3wT11
DzhPcSk0rrzWx0F5pIuK6G1l5j5NRIZDN0TYg6dgy+WlybGV6xhL149qhXzV7+Aw
DnUGMQQ/Wm7LPE2kMQQNEpGQ0XY3RQso4XLMmBD8B91o+9g1Og3xmfljV2tZ5a8u
uZigg90cij2SsbjDoy2+F0UhE5q/SBECji+mtoZKjT+aAse6ERM7QYyhd92Dkz5K
tG0OHYoAKxoDG6HwMDjvOMFpcnIPuxB5AdwIO1RFUQKBgQDSYdAZoH+bsjgYqifU
R1kJuA09mTE7guhw3CSf1NwYjd8hfa4z6/kzuf900toSOA8I6pexlFqb9QY4kMku
Mjf2+NfFFQT2wQ4YIbkhzhlaZX1QNSaU4EMN8UsOtUxOKCAHHrpkzQNbhNh9Xt8F
ojeT07VpF++byMlmnzsl5QVCywKBgQDEmI7Jd12WTdkTU5orrX3qTCZ8efQ7A7KA
MTJVHmdRpAbsnz5hwSDW9xLZ+g9I8HfHfnTLTCELNRl89wPo1Zss8C/LrZXsxur7
yrams4LC0t804oHbBz8Ur5Hqt53MlMvklxo1lUelHCG0ORQ+fcwGk3S4CbalIP0G
TqFDRNL7MQKBgD+Gc3zZfs63oMKp1n790D/kCHN6J2iN3bv+bTyp3I+5fw+w0IIz
FbttxVo0NM7diISruYRQhI+lC+zWozjExytW9mg3MZmEr8nPnQQ9JGCsVot6kRzR
Hs499ukJC3JqIUmlGKlJUmM3GNu6YuNjmR6VBaknJh3HIjFPkV+e6NjDAoGAJLF0
tRWaWhtdkMXh2JUhE0HzTPhWJU2jW1nTUx/BmPNMd42hTw2E25px4k1R3QNE1+86
TVeAM19Nyo0wJZz4wYJy6UkU2oSmByjmvmZy2XoSPwSnyAGqPGooie6LfUuoYpnx
Ql8CaEa/46tjo+ZG1lNfTZpChL+Lekniv3NxDYECgYEAlDx3BlCD8iHbgHjgyUQY
s2Ar9BQcbq321x3czVYmx96C+EFVualLKHaZ0vRAPBXnubFBuTXpzrxsL/rXqAs0
Ld7uRlkVveuLNi6ibPF94vwEGEcl5nB3K31KQ9uhQO0nQL0LYRPvN4PGzRvd2fn4
GepKtvocSzHshFstw2x9DJs=
-----END PRIVATE KEY-----|}
;;

let%expect_test "ax_tls server_config: invalid PEM rejected, valid PEM accepted" =
  let bad_cert = Ax_tls.server_config ~cert:"not pem" ~key:key_pem in
  let bad_key = Ax_tls.server_config ~cert:cert_pem ~key:"not pem" in
  let ok = Ax_tls.server_config ~cert:cert_pem ~key:key_pem in
  print_endline
    (Printf.sprintf
       "bad_cert=%s\nbad_key=%s\nok=%s"
       (match bad_cert with
        | Error m -> "Error(" ^ m ^ ")"
        | Ok _ -> "Ok")
       (match bad_key with
        | Error m -> "Error(" ^ m ^ ")"
        | Ok _ -> "Ok")
       (match ok with
        | Ok _ -> "Ok"
        | Error m -> "Error(" ^ m ^ ")"));
  [%expect
    {|
    bad_cert=Error(empty certificate chain)
    bad_key=Error(No private key)
    ok=Ok
    |}]
;;

let%expect_test "ax_tls server_config: empty chain rejected" =
  print_endline
    (match Ax_tls.server_config ~cert:"" ~key:key_pem with
     | Error m -> "Error(" ^ m ^ ")"
     | Ok _ -> "Ok");
  [%expect {| Error(empty certificate chain) |}]
;;
