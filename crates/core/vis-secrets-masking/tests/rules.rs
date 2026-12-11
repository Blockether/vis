//! Rule tests: each rule finds its secret and leaves look-alikes alone.

use vis_secrets_masking::{Vault, scan};

/// The `(kind, value)` pairs found in `text`.
fn found(text: &str) -> Vec<(&'static str, &str)> {
    scan(text)
        .into_iter()
        .map(|f| (f.kind, &text[f.start..f.end]))
        .collect()
}

fn values(text: &str) -> Vec<&str> {
    found(text).into_iter().map(|(_, v)| v).collect()
}

#[track_caller]
fn finds(text: &str, value: &str) {
    assert!(
        values(text).contains(&value),
        "expected {value:?} in {text:?}, found {:?}",
        found(text)
    );
}

#[track_caller]
fn clean(text: &str) {
    assert!(
        found(text).is_empty(),
        "expected nothing in {text:?}, found {:?}",
        found(text)
    );
}

// Test tokens are built at run time so that no scanner flags this file.
fn tok(prefix: &str, body: &str, n: usize) -> String {
    let body: String = body.chars().cycle().take(n).collect();
    format!("{prefix}{body}")
}

const MIX: &str = "a8Kd02LmQz9XvB4nR7tYcW1pFsH3jE6uG5";
const HEX: &str = "3f9a0c7e1b52d846";

#[test]
fn provider_tokens() {
    let cases = [
        (tok("ghp_", MIX, 36), "github-pat"),
        (tok("gho_", MIX, 36), "github-oauth"),
        (tok("github_pat_", MIX, 82), "github-fine-grained-pat"),
        (tok("glpat-", MIX, 20), "gitlab-pat"),
        (format!("AKIA{}", "Q2W3E4R5T6Y7U2I3"), "aws-access-token"),
        (tok("sk-ant-api03-", MIX, 95), "anthropic-api-key"),
        (tok("AIza", MIX, 35), "gcp-api-key"),
        (tok("npm_", MIX, 36), "npm-access-token"),
        (
            tok("hf_", "abcdefghijklmnopqrstuvwxyzQWERTYUIOP", 34),
            "huggingface-access-token",
        ),
        (tok("sk_live_", MIX, 24), "stripe-access-token"),
        (tok("dop_v1_", HEX, 64), "digitalocean-pat"),
        (tok("shpat_", HEX, 32), "shopify-access-token"),
        (
            tok("xoxb-1234567890-1234567890-", MIX, 24),
            "slack-bot-token",
        ),
        (
            format!(
                "{}.{}.{}",
                tok("SG.", MIX, 22),
                tok("", MIX, 20),
                tok("", MIX, 22)
            ),
            "sendgrid-api-token",
        ),
        (tok("pypi-AgEIcHlwaS5vcmc", MIX, 60), "pypi-upload-token"),
        (
            format!(
                "eyJhbGciOiJIUzI1NiJ9.{}.{}",
                tok("eyJzdWIiOi", MIX, 30),
                tok("", MIX, 30)
            ),
            "jwt",
        ),
        (tok("sk-proj-", MIX, 60), "openai-api-key"),
        (
            format!("123456789:AA{}", tok("", MIX, 33)),
            "telegram-bot-token",
        ),
    ];
    for (token, kind) in cases {
        let text = format!("config: {token}\n");
        assert_eq!(found(&text), vec![(kind, token.as_str())], "{token}");
    }
}

#[test]
fn provider_examples_and_fillers_stay() {
    clean("aws_access_key_id = AKIAIOSFODNN7EXAMPLE");
    clean(&format!("token: ghp_{}", "x".repeat(36)));
    clean("see the ghp_ prefix and AKIA keys in the docs");
}

#[test]
fn keyed_provider_values() {
    let v = tok("", "q8w7e6r5t4y3u2i1o0p9a8s7d6f5g4h3j2k1", 40);
    finds(
        &format!(
            "aws_secret_access_key = {}",
            tok("", "wJalrXUtnFEMI/K7MDENGbPxRfiCYzQ8vL2mN4pT", 40)
        ),
        &tok("", "wJalrXUtnFEMI/K7MDENGbPxRfiCYzQ8vL2mN4pT", 40),
    );
    finds(&format!("DATADOG_TOKEN={v}"), &v);
}

#[test]
fn private_keys() {
    let body = "MIIEowIBAAKCAQEA0Z3VS5JJcds3xfn/ygWyF8PbnGy0AHB7MhgHcTz6sE2I2yPB\naIlb6YjS1V2pQ3w4e5r6t7y8u9i0o1p2a3s4d5f6g7h8j9k0l1z2x3c4v5b6n7m8\n";
    let pem = format!("-----BEGIN RSA PRIVATE KEY-----\n{body}-----END RSA PRIVATE KEY-----");
    assert_eq!(values(&format!("key:\n{pem}\nnext")), vec![pem.as_str()]);
    let open = format!("-----BEGIN OPENSSH PRIVATE KEY-----\n{body}");
    assert_eq!(
        values(&format!("{open}\nthat was the key")),
        vec![open.trim_end()]
    );
    let json = format!(
        "\"private_key\": \"-----BEGIN PRIVATE KEY-----\\n{}\\n-----END PRIVATE KEY-----\\n\"",
        body.replace('\n', "\\n")
    );
    let f = found(&json);
    assert_eq!(f.len(), 1);
    assert!(
        f[0].1.starts_with("-----BEGIN PRIVATE KEY-----")
            && f[0].1.ends_with("-----END PRIVATE KEY-----")
    );
    let pgp = format!(
        "-----BEGIN PGP PRIVATE KEY BLOCK-----\n\n{body}=AbCd\n-----END PGP PRIVATE KEY BLOCK-----"
    );
    assert_eq!(values(&pgp), vec![pgp.as_str()]);
    clean("-----BEGIN CERTIFICATE-----\nMIIBszCCAVmgAwIBAgIU\n-----END CERTIFICATE-----");
    clean("-----BEGIN PUBLIC KEY-----\nMIIBIjANBgkqhkiG9w0BAQEFAAOC\n-----END PUBLIC KEY-----");
}

#[test]
fn url_credentials() {
    finds(
        "DATABASE_URL=postgres://app:Xk9#mQ2vL7pR@db.internal:5432/app",
        "Xk9#mQ2vL7pR",
    );
    finds("redis://:s3cr3tR3dis99@cache:6379/0", "s3cr3tR3dis99");
    clean("see https://example.com/docs/page?x=1 and http://localhost:8080/");
    clean("postgres://user:${DB_PASSWORD}@db/app");
    clean("git clone https://github.com/org/repo.git");
}

#[test]
fn assignments() {
    finds("DB_PASSWORD=Tr0ub4dor&3x", "Tr0ub4dor&3x");
    finds(
        "export API_TOKEN=\"9fK2mQ8vL3pR7tX1zB6nW4yC\"",
        "9fK2mQ8vL3pR7tX1zB6nW4yC",
    );
    finds("  password: Wolke7Kranich!\n", "Wolke7Kranich!");
    finds(
        "{\"client_secret\": \"Zt8qP1vK9mX3rL7wB2nC5yH4\"}",
        "Zt8qP1vK9mX3rL7wB2nC5yH4",
    );
    finds(
        "secret_key = 'f8a3c91e7b2d4605a9e1c3b7d2f40865'",
        "f8a3c91e7b2d4605a9e1c3b7d2f40865",
    );
    finds(
        "Server=db;User Id=sa;Password=Pa55w0rd!2024;",
        "Pa55w0rd!2024",
    );
    finds(
        "<add key=\"ApiKey\" value=\"k3J9mQ2xV8pL5rT7wZ1nB4cY\" />",
        "k3J9mQ2xV8pL5rT7wZ1nB4cY",
    );
}

#[test]
fn assignment_look_alikes_stay() {
    clean("password = request.form['password']");
    clean("token = get_token()");
    clean("password: ${DB_PASSWORD}");
    clean("api_key = os.environ[\"API_KEY\"]");
    clean("PASSWORD=changeme");
    clean("password: <your-password>");
    clean("token: string;");
    clean("max_tokens = 4096");
    clean("password_length: 16");
    clean("secret: \"{{ .Values.secret }}\"");
    clean("if password == confirm_password:");
    clean("token_type: bearer");
    clean("key: value");
    clean("\"password\": \"********\"");
    clean("auth_url: https://auth.example.com/oauth/token");
}

#[test]
fn headers_and_flags() {
    let t = tok("", MIX, 32);
    finds(&format!("Authorization: Bearer {t}"), &t);
    finds(
        &format!("curl -H \"Authorization: Bearer {t}\" https://api.x.io"),
        &t,
    );
    finds(
        "Authorization: Basic dXNlcjpwYXNzd29yZDEyMw==",
        "dXNlcjpwYXNzd29yZDEyMw==",
    );
    finds(&format!("X-Api-Key: {t}"), &t);
    finds("mysql -u root -pS3cretPw9 app", "S3cretPw9");
    finds("sshpass -p 'Qw3rty!Pass' ssh host", "Qw3rty!Pass");
    finds(
        "docker login -u bot -p Hj7kL9mN2pQ4 registry.io",
        "Hj7kL9mN2pQ4",
    );
    finds("curl -u admin:Adm1nPa55 https://x.io", "Adm1nPa55");
    finds("tool --password Zx8Cv7Bn6M deploy", "Zx8Cv7Bn6M");
    clean("mkdir -p build/out && ssh -p 2222 host");
    clean("tool --password-file /etc/pass.txt");
}

#[test]
fn prose_and_seeds() {
    finds(
        "The password is Gr33nTea!42 for the staging box.",
        "Gr33nTea!42",
    );
    finds("Das Passwort lautet Sonne2024Mond", "Sonne2024Mond");
    clean("The password is required for login.");
    let seed =
        "abandon ability able about above absent absorb abstract absurd abuse access accident";
    finds(&format!("seed: {seed}\n"), seed);
    clean("the able abuse of access above all");
}

#[test]
fn generic_tokens_need_context() {
    let t = tok("", "Hq7Lm2Xv9Kp4Rt8Wz3Nc6Yb1Fd5Gs0J", 32);
    finds(&format!("my service token is {t}"), &t);
    clean(&format!(
        "commit {} by alice",
        "8f3a2c1d9e7b6a5f4c3d2e1f0a9b8c7d6e5f4a3b"
    ));
    clean(&format!("id {t} in the list"));
    clean(
        "uuid 123e4567-e89b-12d3-a456-426614174000 sha256 e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855",
    );
}

#[test]
fn shell_and_file_formats() {
    finds(
        "$ mysql -h db -u root -p'E#Jei!H$zG#IR0wM' shop",
        "E#Jei!H$zG#IR0wM",
    );
    finds(
        "$ redis-cli -h cache.internal -a 'QAfY3F2Y=e-wR' ping",
        "QAfY3F2Y=e-wR",
    );
    clean("$ ls -a /tmp");
    finds("db.internal:5432:app:app:Xq7#mPl2vR9k\n", "Xq7#mPl2vR9k");
    finds(
        "{\"text\":\"*:5432:app:postgres:Ry8$kLm2Qp7w\\n\"}",
        "Ry8$kLm2Qp7w",
    );
    clean("12:04:55:01:99\n");
    finds("use pass Kopernik_8687* for the vpn", "Kopernik_8687*");
}

#[test]
fn references_certificates_and_doc_keys_stay() {
    clean("postgres://user:${DB_PASSWORD}@db/app");
    clean("password: \"{{ vault_db_password }}\"");
    clean("API_TOKEN=$GITHUB_TOKEN");
    // base64 of "-----BEGIN CERTIFICATE-----" is a kubeconfig CA, not a key.
    clean(
        "certificate-authority-data: LS0tLS1CRUdJTiBDRVJUSUZJQ0FURS0tLS0tCk1JSUJnekNDQVN1Z0F3SUJBZ0lVQm5BV1RXVURSdGRz",
    );
    clean(&format!(
        "Stripe test mode example: `{}`",
        tok("sk_test_", "4eC39HqLyjWDarjtT1zdp7dc", 24)
    ));
    clean("<input placeholder=\"Begins with -----BEGIN RSA PRIVATE KEY-----\">");
}

#[test]
fn json_escaped_env_dump() {
    let text = "{\"out\":\"HOME=/home/dev\\nTERM_SESSION_ID=C9B1453C-D58C-4F3D-9072-DBC8A725BCDC\\nSIGNING_KEY=3b313661fe9c884e4bf7509c2efd9984\\nLANG=C\"}";
    assert_eq!(values(text), vec!["3b313661fe9c884e4bf7509c2efd9984"]);
}

#[test]
fn code_shaped_values_stay() {
    // References to values held elsewhere.
    clean("password = \"${DB_PASSWORD}\"");
    clean("token: $(cat /run/secrets/token)");
    clean("secret = \"%(secret)s\"");
    clean("api_key=$OPENAI_API_KEY");
    // Code: member access, calls, other variable names, SQL, format strings.
    clean("    password = form.cleaned_data[\"password\"]");
    clean("        token = request.headers.get(\"X-Token\")");
    clean("    secret_key = settings.SECRET_KEY");
    clean("  password: getPasswordFromVault(userId),");
    clean("PASSWORD_QUERY = \"SELECT password FROM users WHERE id = %s\"");
    clean("log.info(\"token: %s\", tokenValue)");
    // Value equals the name; file names; stored hashes; fixture words.
    clean("password: password");
    clean("secret_file: secrets/prod.yaml");
    clean("password_hash = \"$argon2id$v=19$m=65536,t=3,p=4$c2FsdHNhbHQ$aGFzaGhhc2hoYXNoaGFzaA\"");
    clean("password: hunter2");
    clean("assertEquals(\"test-token\", token);");
    // Markup and translation strings.
    clean("<label for=\"password\">Password</label>");
    clean("\"password\": \"Passwort\",");
}

#[test]
fn netrc_and_ampersand_values() {
    finds(
        "machine api.example.net\n  login deploy\n  password Ks8#vQ2mLp9x\n",
        "Ks8#vQ2mLp9x",
    );
    finds(
        "machine git.internal login ci password Jf4!nB7tWq2z",
        "Jf4!nB7tWq2z",
    );
    clean("Please enter your password below and press continue.");
    finds("DB_PASSWORD=Tr0ub4dor&3x", "Tr0ub4dor&3x");
}

#[test]
fn vault_round_trip_and_stable_markers() {
    let secret = tok("ghp_", MIX, 36);
    let text = format!("a {secret} b {secret} c PASSWORD=Hj7kL9mN2pQ4x\n");
    let mut vault = Vault::new(7);
    let masked = vault.mask(&text);
    assert!(!masked.contains(&secret) && !masked.contains("Hj7kL9mN2pQ4x"));
    assert_eq!(vault.restore(&masked), text);
    let markers: Vec<&str> = masked
        .split_whitespace()
        .filter(|w| w.starts_with("[REDACTED:github-pat:"))
        .collect();
    assert_eq!(markers.len(), 2);
    assert_eq!(markers[0], markers[1]);
    assert_eq!(vault.reveal(markers[0]), Some(secret.as_str()));
    assert_eq!(Vault::new(7).mask(&text), masked);
    assert_ne!(Vault::new(8).mask(&text), masked);
}

#[test]
fn adversarial_inputs_finish() {
    let big = "=".repeat(1_000_000);
    assert!(scan(&big).is_empty());
    let b64 = format!(
        "token: {}",
        tok(
            "",
            "QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVo0NTY3ODkr",
            2_000_000
        )
    );
    let _ = scan(&b64);
    let open = format!(
        "-----BEGIN RSA PRIVATE KEY-----\n{}",
        "-----BEGIN RSA PRIVATE KEY-----\nabc\n".repeat(20_000)
    );
    let _ = scan(&open);
    let colons = "a:".repeat(500_000);
    assert!(scan(&colons).is_empty());
    let urls = "x://@".repeat(200_000);
    let _ = scan(&urls);
}

/// Rules that start with a broad class are found by an inner literal, also at the start
/// of the text and after other tokens; a value too short before the literal stays.
#[test]
fn anchored_rules() {
    let azure = format!("ab1{}Q~{}", 7, tok("", MIX, 32));
    let maxmind = format!("{}_{}_mmk", tok("", MIX, 6), tok("", MIX, 29));
    let tf = format!(
        "{}.atlasv1.{}",
        tok("", "a8kd02lmqz9xvb4n", 14),
        tok("", MIX, 64)
    );
    for (v, kind) in [
        (&azure, "azure-ad-client-secret"),
        (&maxmind, "maxmind-license-key"),
        (&tf, "hashicorp-tf-api-token"),
    ] {
        assert!(
            found(v).contains(&(kind, v.as_str())),
            "{kind}: {:?}",
            found(v)
        );
        let text = format!("token list: {v} end");
        assert!(
            found(&text).contains(&(kind, v.as_str())),
            "{kind}: {:?}",
            found(&text)
        );
    }
    clean("x Q~ y");
    clean(&format!("{}_mmk", tok("", MIX, 20)));
}

/// A name seen twice is classified the same way both times (the scanner caches names).
#[test]
fn repeated_names_keep_their_class() {
    let text = "user=alice\npassword=Wolke7Kranich!\nuser=bob\npassword=Tisch9Lampe?x\n";
    let v = values(text);
    assert!(
        v.contains(&"Wolke7Kranich!") && v.contains(&"Tisch9Lampe?x"),
        "{v:?}"
    );
    assert!(!v.contains(&"alice") && !v.contains(&"bob"), "{v:?}");
}

/// Tokens right after a JSON escape (`\n`, `\t`, `\u0027`) are found, and the span starts
/// after the escape.
#[test]
fn tokens_after_json_escapes() {
    let tokens = [
        tok("sk-ant-api03-", MIX, 95),
        tok("ghp_", MIX, 36),
        tok("sk-proj-", MIX, 60),
        format!("AKIA{}", "Q2W3E4R5T6Y7U2I3"),
    ];
    for t in &tokens {
        for esc in ["\\n", "\\t", "\\r", "\\u0027"] {
            let text = format!("{{\"output\":\"ok{esc}{t}\"}}");
            assert!(
                values(&text).contains(&t.as_str()),
                "{text}: {:?}",
                found(&text)
            );
        }
    }
}

/// A `NAME=value` inside quotes or a JSON string keeps `&` in the value.
#[test]
fn assignments_inside_strings() {
    finds("\"DB_PASSWORD=Tr0ub4dor&3-RXVd6M\"", "Tr0ub4dor&3-RXVd6M");
    finds(
        "{\"env\":\"HOME=/root\\nDB_PASSWORD=Tr0ub4dor&3-RXVd6M\\nX=1\"}",
        "Tr0ub4dor&3-RXVd6M",
    );
}

/// Passphrases of several words after a password name.
#[test]
fn spaced_passphrases() {
    finds(
        "PASS=correct horse battery staple",
        "correct horse battery staple",
    );
    finds(
        "PASSWORD=\"correct horse battery staple\"",
        "correct horse battery staple",
    );
    finds(
        "db_password: 'correct horse battery staple'\n",
        "correct horse battery staple",
    );
    clean("PASSWORD=\"your password here\"");
    clean("PASSWORD=\"change me please now\"");
    clean("password = get the password from the vault\n");
    clean("{\"passwordSetRemotely\": \"definida por otro participante\"}");
}

/// Flag values: a token glued to `-p`, and a password with `&` read to the next blank.
#[test]
fn flag_values_to_blank() {
    let t = tok("ghp_", MIX, 36);
    finds(&format!("mysql -u root -p{t} db"), &t);
    finds(&format!("tool -p{t}"), &t);
    finds(
        "docker login -u me -p Tr0ub4dor&3-RXVd6M registry.io",
        "Tr0ub4dor&3-RXVd6M",
    );
}

/// Overlapping findings merge into one span, so no part of either leaks.
#[test]
fn overlapping_findings_merge() {
    let body = "b3BlbnNzaC1rZXktdjEAAAAABG5vbmUAAAAEbm9uZQAAAAAAAAABAAAAMwAAAAtzc2gtZW\nQyNTUxOQAAACDx4kJ8mQ2vL7pR3tX9zB6nW4yC1dF5gH0jK2lM4nP6qAAAAJh0kQ2v\n";
    let key =
        format!("-----BEGIN OPENSSH PRIVATE KEY-----\n{body}-----END OPENSSH PRIVATE KEY-----");
    let text = format!("token=Zq8Lm2Xv9Rt4Wp7Kd3{key}\n");
    let f = scan(&text);
    let covered: usize = f.iter().map(|x| x.end - x.start).sum();
    assert!(
        f.iter()
            .any(|x| x.start <= text.find("-----BEGIN").unwrap_or(0)
                && x.end >= text.find("-----END").unwrap_or(0)),
        "{f:?}"
    );
    for w in f.windows(2) {
        assert!(w[0].end <= w[1].start, "{f:?}");
    }
    assert!(covered >= key.len(), "{f:?}");
}

/// Short inputs never panic, including ones shorter than a needle.
#[test]
fn short_inputs_never_panic() {
    for s in [
        "--verbose",
        "-----END$",
        "-----BEGI",
        "-",
        "--",
        "://",
        "Q~",
        "_mmk",
        "\\",
        "\\u00",
        "a=",
        "=",
        ":",
    ] {
        let _ = scan(s);
    }
}

#[test]
fn s3_buckets() {
    finds(
        "https://acme-prod-logs.s3.amazonaws.com/a.png",
        "acme-prod-logs",
    );
    finds(
        "u = 'https://acme-data.s3.eu-west-1.amazonaws.com/x'",
        "acme-data",
    );
    finds("aws s3 cp s3://acme-backups/2024/ .", "acme-backups");
    finds(
        "GET https://s3.us-east-2.amazonaws.com/acme-assets/k",
        "acme-assets",
    );
    clean("aws s3 cp s3://my-bucket/key .");
    clean("see s3://example-bucket and https://example.s3.amazonaws.com/");
}

#[test]
fn basic_credentials() {
    // base64 of `deploy:Wx7#kq2LpZ`
    finds(
        "eq(\"Basic ZGVwbG95Old4NyNrcTJMcFo=\")",
        "ZGVwbG95Old4NyNrcTJMcFo=",
    );
    clean("WWW-Authenticate: Basic realm=\"api\"");
    // `Aladdin:open sesame` from RFC 7617
    clean("Basic QWxhZGRpbjpvcGVuIHNlc2FtZQ==");
    // decodes to bytes without a colon
    clean("Basic SGVsbG8gd29ybGQh");
}

#[test]
fn totp_seeds() {
    finds(
        "otp = ROTP::TOTP.new('JBSWY3DPEHPK3PXQ')",
        "JBSWY3DPEHPK3PXQ",
    );
    finds(
        "otpauth://totp/Acme:ada?secret=KZXW6YTBOI2DCMRTGQ3TQOJU&issuer=Acme",
        "KZXW6YTBOI2DCMRTGQ3TQOJU",
    );
    clean("MFA_SETTING_NAME_FOR_THE_APP = 1");
    clean("build ABCDEFGH23456ABC finished");
}

#[test]
fn quoted_passwords_without_assignment() {
    finds("CREATE USER blog WITH PASSWORD 'Kx9vQe2Lm';", "Kx9vQe2Lm");
    finds(
        "psql -c \"ALTER ROLE app PASSWORD 'Kx9vQe2Lm'\"",
        "Kx9vQe2Lm",
    );
    finds(
        "CREATE USER 'app'@'%' IDENTIFIED BY 'Kx9vQe2Lm';",
        "Kx9vQe2Lm",
    );
    finds("dataSource.setPassword(\"Kx9vQe2Lm\");", "Kx9vQe2Lm");
    finds("process.env['PGPASSWORD'] = 'Kx9vQe2Lm'", "Kx9vQe2Lm");
    finds("if (password === 'Kx9vQe2Lm') {", "Kx9vQe2Lm");
    // Calls that read or check a password take a user name, not the password.
    clean("valid, err := ldapClient.CheckUserPassword(\"john\")");
    clean("hash := util.EncodePassword(\"john\")");
    clean("label = t('password')");
}
