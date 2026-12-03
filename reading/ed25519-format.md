# Ed25519 key encoding: why `format: "der"` with `pkcs8` and `spki`

The `type` was not really a choice. For an Ed25519 key, Node accepts exactly one value for each half. The choice that mattered was `format: "der"`, with base64 on top. To see why, it helps to start with a few topics that look unrelated.

## Part 1: bytes don't describe themselves

An Ed25519 private key is 32 random bytes. The public key is another 32 bytes computed from them. A private key from a throwaway pair:

~~~
548a0d16657e45bac79b11bcea3fb02eebf696af2ed09fbce449fcfe73e0c58e
~~~

From the bytes alone you can't tell what this is. It could be an Ed25519 private key. It could also be an X25519 key (used for key exchange, not signing), an AES-256 key, an HMAC secret or a SHA-256 hash. All of them are 32 bytes, and nothing in the bytes says which.

File formats ran into this long ago. A PNG file starts with the bytes `\x89PNG` and a PDF starts with `%PDF`, so a program can tell what a file is from its bytes, without trusting the file name.

So any format for storing a key has to answer three questions:

1. Which algorithm is this key for?
2. Is it the private half or the public half?
3. What are the key bytes?

Raw bytes answer only the third.

## Part 2: one value, exactly one encoding

In the 1980s, telecom standards groups needed machines from different vendors to exchange structured data. They made **ASN.1**, a language for describing data shapes (a bit like a protobuf schema or a TypeScript type), plus rules for turning those shapes into bytes.

The first rules, **BER**, allowed several byte sequences for the same value. A length, for example, could be written in short or long form, and both were valid. That was fine for sending data, because the receiver decodes either one and gets the same value.

It stops being fine once you **sign** the data. A signature covers bytes, not meaning. If a certificate could be encoded two ways, signer and verifier could produce different bytes for the same certificate, and a valid signature would fail to verify. Decoding a certificate and encoding it again could also break its signature without changing any value.

So they defined a stricter subset, **DER** (Distinguished Encoding Rules). Under DER every value has exactly one valid encoding. "Distinguished" means "the single permitted one."

The encoding is type-length-value: one byte for the type, then the length, then the content. An Ed25519 public key in DER, split into its parts:

~~~
30 2a                    SEQUENCE, 42 bytes follow
   30 05                 SEQUENCE, 5 bytes follow   <- "which algorithm"
      06 03 2b 65 70     OBJECT IDENTIFIER 1.3.101.112  (= Ed25519)
   03 21 00              BIT STRING, 33 bytes (first byte 00 = no unused bits)
      2d0fdcc5...f907    the 32 public key bytes
~~~

`2b 65 70` decodes to `1.3.101.112`, the registered identifier for Ed25519. That answers question 1.

## Part 3: who defined these shapes

DER is only an encoding; someone still has to define what the structure contains. Two standards did.

- **SPKI** (SubjectPublicKeyInfo) comes from X.509, the certificate standard. Every TLS certificate a browser checks has one inside, holding the server's public key. Its shape is `SEQUENCE { algorithm, publicKey }`, as shown above.
- **PKCS#8** comes from the Public-Key Cryptography Standards that RSA Labs published in the 1990s. Number 8 is the "Private-Key Information Syntax." Its shape is `SEQUENCE { version, algorithm, privateKey }`.

The private key in PKCS#8 DER:

~~~
30 2e                    SEQUENCE, 46 bytes
   02 01 00              INTEGER 0              <- version
   30 05 06 03 2b 65 70  algorithm: Ed25519     <- same identifier as above
   04 22 04 20 548a...   OCTET STRING containing the 32 private bytes
~~~

Both structures carry the algorithm identifier, and which structure it is tells you whether you have the private or the public half. That answers questions 1 and 2, which raw bytes cannot.

This is also why `type` is not a choice. Node's other values are `pkcs1`, which is RSA only, and `sec1`, which is for older elliptic-curve keys. Node refuses both for Ed25519 with `ERR_CRYPTO_INCOMPATIBLE_KEY_OPTIONS`. An Ed25519 private key is always `pkcs8` and its public key is always `spki`.

## Part 4: email that broke binary data

Early email carried only 7-bit text, and mail servers would damage arbitrary bytes. **PEM** (Privacy-Enhanced Mail, 1993) handled that: base64 the binary, wrap it at 64 characters and add label lines around it. The secure-mail project itself failed, but its file format is still everywhere:

~~~
-----BEGIN PRIVATE KEY-----
MC4CAQAwBQYDK2VwBCIEIFSKDRZlfkW6x5sRvOo/sC7r9pavLtCfvORJ/P5z4MWO
-----END PRIVATE KEY-----
~~~

The middle line is base64 of the PKCS#8 DER bytes from Part 3. PEM adds nothing else except the label lines and line breaks. Every `.pem` file is DER inside.

## Part 5: the actual choice

Node can export a key in three formats:

| format | what you get                                          | contains the algorithm? |
| ------ | ----------------------------------------------------- | ----------------------- |
| `pem`  | multi-line text with BEGIN/END lines                  | yes, in the DER inside  |
| `der`  | binary bytes, which we base64 into one line           | yes                     |
| `jwk`  | JSON: `{"kty":"OKP","crv":"Ed25519","d":"…","x":"…"}` | yes, `crv`              |

The key goes into an environment variable, and from there into k8s secrets and `.env` files. Line breaks are fragile in all of those: dotenv needs quotes for multi-line values, YAML needs `|`, and someone eventually pastes a literal `\n`.

So the key is DER, base64'd. The result is the PEM body without the label lines or line breaks:

~~~
ATRONACH_TOKEN_PRIVATE_KEY=MC4CAQAwBQYDK2VwBCIEIFSKDRZlfkW6x5sRvOo/sC7r9pavLtCfvORJ/P5z4MWO
~~~

Dropping the label lines loses nothing, because "PRIVATE KEY" is already stated by the structure inside the bytes.

Every Ed25519 key encoded this way starts with the same characters: private keys with `MC4CAQAwBQYDK2Vw…` and public keys with `MCowBQYDK2VwAyEA…`. Those are the header bytes from Part 3 after base64, so you can tell the two halves apart on sight.

JWK would also have worked: it describes itself, and it is what the JWT world uses. DER was picked because it gives one shorter string, with no JSON quoting inside an env var.

## Part 6: why raw bytes would have been worse

Back to Part 1. If only the 32 raw bytes were stored, the loading code would have to tell Node "this is Ed25519," because the bytes can't. A 32-byte HMAC secret pasted by mistake, or a key for another algorithm, would load without complaint.

With DER, the algorithm identifier comes inside the key. `createPrivateKey` reads `1.3.101.112`, and `packages/atronach-token/src/mint.ts` checks that the key really is Ed25519 and throws otherwise. A wrong key fails at boot, not on the first signature.

The same idea answers a design question: **who decides the algorithm?**

- In a JWT, the token states its algorithm in its header (`alg`). The token comes from whoever sent the request, possibly an attacker. A verifier that trusts that field can be told `alg: none`, or be switched to a weaker algorithm.
- In the atronach token, the algorithm is stated by the **key**, and the key comes from our own secret store. The token holds only claims and a signature, and the verifier uses whatever algorithm its key says.

Part 1 says data needs to state what it is, and Part 3 shows that DER keys do. The design puts that statement in the key we trust, never in the token we receive.

Part 2 applies to the token too. DER exists because a signature covers bytes, not meaning, and JSON has the same problem BER had: `{"a":1,"b":2}` and `{"b":2, "a":1}` are the same object as different bytes. That's why the token signs the base64url payload string itself. The verifier checks the signature against the exact bytes it received, before parsing any JSON, so nobody ever has to rebuild those bytes.

## Follow-up: does JWK have the JSON key-order problem?

Not when it is only loaded. Key order matters only when someone **signs or hashes** the bytes. Loading a JWK means parsing it and reading each field by name (`crv`, `x`, `d`). Reading by name gives the same result whatever order the fields come in, the same way `obj.a` doesn't care where `a` sits in the object.

The token is different because of the signature. Change one byte of the payload and verification fails, even if it parses to the same object. That's why the verifier checks the exact bytes it received, not bytes rebuilt from the parsed JSON.

JWK does run into it when you need a hash *of a key*, for example a short ID that says which key signed something. Hashing `{"kty":"OKP","crv":"Ed25519","x":"…"}` and `{"crv":"Ed25519","kty":"OKP","x":"…"}` gives two IDs for one key. RFC 7638 ("JWK Thumbprint") fixes this the way DER did for ASN.1: it defines one allowed form (only the required fields, in alphabetical order, no whitespace), and you hash that form.

JWT takes the same route as the atronach token. It never makes JSON canonical: it signs `base64url(header) + "." + base64url(payload)` exactly as sent, and the verifier checks those characters before parsing.

The rule across all of these:

| Case                  | Bytes signed or hashed? | Order matters? |
| --------------------- | ----------------------- | -------------- |
| Data you only read    | No                      | No             |
| Data you sign or hash | Yes                     | Yes            |

For the second case there are two fixes:

1. **One allowed encoding** (DER, JWK Thumbprint), so anyone can rebuild the same bytes.
2. **Keep the original bytes** (JWT, the atronach token), so nobody has to rebuild them.