//! Apple ID/app-specific-password authentication for the Notary v2 protocol.
//! Token exchange reference: apple-platform-rs upstream PR 310. No Mac is used.
use anyhow::{Context, Result, anyhow, ensure};
use app_store_connect::notary_api::{
    NewSubmissionRequest, NewSubmissionResponse, SubmissionLogResponse, SubmissionResponse,
    SubmissionResponseStatus,
};
use base64::{Engine, engine::general_purpose::STANDARD};
use reqwest::{
    Method,
    blocking::{Client as HttpClient, Response},
    header::HeaderValue,
};
use serde::{Deserialize, de::DeserializeOwned};
use std::{
    io::Read,
    path::Path,
    sync::Mutex,
    time::{Duration, Instant},
};
use zeroize::Zeroizing;

struct Token {
    value: Zeroizing<String>,
    created: Instant,
}

pub(super) struct Client {
    http: HttpClient,
    base: String,
    user: String,
    password: Zeroizing<String>,
    team: String,
    token: Mutex<Option<Token>>,
}

fn http_client(https_only: bool) -> Result<HttpClient> {
    // Custom authentication headers must never be forwarded through redirects.
    Ok(HttpClient::builder()
        .https_only(https_only)
        .redirect(reqwest::redirect::Policy::none())
        .connect_timeout(Duration::from_secs(30))
        .timeout(Duration::from_secs(120))
        .build()?)
}

fn json<T: DeserializeOwned>(response: reqwest::Result<Response>) -> Result<T> {
    let response = response
        .map_err(|error| error.without_url())
        .context("contacting Apple notary service")?;
    ensure!(
        response.status().is_success(),
        "Apple notary service returned HTTP {}",
        response.status().as_u16()
    );
    // Never include response bodies or signed download URLs in errors. They can
    // contain a token, temporary S3 credentials, or a credential-bearing URL.
    const MAX_RESPONSE: u64 = 32 * 1024 * 1024;
    let mut bytes = Zeroizing::new(Vec::new());
    response
        .take(MAX_RESPONSE + 1)
        .read_to_end(&mut bytes)
        .map_err(|_| anyhow!("reading Apple notary response failed"))?;
    ensure!(
        bytes.len() as u64 <= MAX_RESPONSE,
        "Apple notary response exceeds limit"
    );
    serde_json::from_slice(&bytes).map_err(|_| anyhow!("invalid JSON in Apple notary response"))
}

impl Client {
    pub fn new(user: String, password: Zeroizing<String>, team: String) -> Result<Self> {
        ensure!(
            !user.is_empty() && !user.contains(':') && !user.chars().any(char::is_control),
            "invalid APPLE_NOTARY_USER"
        );
        ensure!(!password.is_empty(), "APPLE_NOTARY_PASS is empty");
        ensure!(
            team.len() == 10 && team.bytes().all(|b| b.is_ascii_alphanumeric()),
            "invalid APPLE_TEAM_ID"
        );
        Ok(Self {
            http: http_client(true)?,
            base: "https://appstoreconnect.apple.com/notary/v2".into(),
            user,
            password,
            team,
            token: Mutex::new(None),
        })
    }

    pub fn authenticate(&self) -> Result<()> {
        self.token()
            .context("authenticating APPLE_NOTARY_USER/PASS for APPLE_TEAM_ID")?;
        Ok(())
    }

    fn token(&self) -> Result<Zeroizing<String>> {
        let mut cache = self
            .token
            .lock()
            .map_err(|_| anyhow!("Apple token cache unavailable"))?;
        if let Some(token) = cache.as_ref() {
            if token.created.elapsed() < Duration::from_secs(120) {
                return Ok(token.value.clone());
            }
        }
        let raw = Zeroizing::new(format!("{}:{}", self.user, self.password.as_str()));
        let mut basic = Zeroizing::new(String::from("Basic "));
        STANDARD.encode_string(raw.as_bytes(), &mut basic);
        let mut authorization = HeaderValue::from_str(basic.as_str())?;
        authorization.set_sensitive(true);
        #[derive(Deserialize)]
        struct AspResponse {
            data: AspData,
        }
        #[derive(Deserialize)]
        struct AspData {
            attributes: AspAttributes,
        }
        #[derive(Deserialize)]
        struct AspAttributes {
            token: String,
        }
        let response: AspResponse = json(
            self.http
                .get(format!("{}/asp", self.base))
                .header("Accept", "application/json")
                .header("X-Developer-Team-ID", &self.team)
                .header("X-Developer-Authorization", authorization)
                .send(),
        )?;
        ensure!(
            !response.data.attributes.token.is_empty(),
            "Apple returned an empty authentication token"
        );
        let value = Zeroizing::new(response.data.attributes.token);
        *cache = Some(Token {
            value: value.clone(),
            created: Instant::now(),
        });
        Ok(value)
    }

    fn api<T: DeserializeOwned>(
        &self,
        method: Method,
        path: &str,
        body: Option<&NewSubmissionRequest>,
    ) -> Result<T> {
        let token = self.token()?;
        let mut request = self
            .http
            .request(method, format!("{}{path}", self.base))
            .bearer_auth(token.as_str())
            .header("Accept", "application/json");
        if let Some(body) = body {
            request = request.json(body);
        }
        json(request.send())
    }

    fn create_submission(&self, package: &Path) -> Result<NewSubmissionResponse> {
        let request = NewSubmissionRequest {
            notifications: Vec::new(),
            sha256: crate::hash::hash_file(package)?.sha256,
            submission_name: package
                .file_name()
                .and_then(|n| n.to_str())
                .context("invalid notary package filename")?
                .into(),
        };
        self.api(Method::POST, "/submissions", Some(&request))
    }

    pub fn submit(
        &self,
        package: &Path,
        record_id: &mut dyn FnMut(&str) -> Result<()>,
    ) -> Result<String> {
        let submission = self.create_submission(package)?;
        Self::upload(package, submission, record_id)
    }

    pub(super) fn upload(
        package: &Path,
        submission: NewSubmissionResponse,
        record_id: &mut dyn FnMut(&str) -> Result<()>,
    ) -> Result<String> {
        super::valid_id(&submission.data.id)?;
        // Checkpoint the public ID before using Apple's temporary credentials.
        // A failed checkpoint must prevent any upload.
        record_id(&submission.data.id)?;
        let upload = submission.data.attributes;
        // Only the temporary credentials returned by Apple authorize this upload.
        // No host AWS profile, endpoint override, or persistent credentials are used.
        let credentials = aws_credential_types::Credentials::new(
            upload.aws_access_key_id,
            upload.aws_secret_access_key,
            Some(upload.aws_session_token),
            None,
            "drt-apple-notary",
        );
        let config = aws_sdk_s3::Config::builder()
            .behavior_version_latest()
            .region(aws_sdk_s3::config::Region::new("us-west-2"))
            .credentials_provider(credentials)
            .build();
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()?;
        runtime.block_on(async {
            let body = aws_sdk_s3::primitives::ByteStream::from_path(package)
                .await
                .context("opening signed package for Apple upload")?;
            aws_sdk_s3::Client::from_conf(config)
                .put_object()
                .bucket(upload.bucket)
                .key(upload.object)
                .body(body)
                .send()
                .await
                .map_err(|_| anyhow!("Apple temporary-credential package upload failed"))?;
            Ok::<_, anyhow::Error>(())
        })?;
        Ok(submission.data.id)
    }

    pub fn wait(&self, id: &str, timeout: Duration) -> Result<bool> {
        super::valid_id(id)?;
        let started = Instant::now();
        loop {
            let response: SubmissionResponse =
                self.api(Method::GET, &format!("/submissions/{id}"), None)?;
            ensure!(
                response.data.id == id,
                "Apple returned a different submission ID"
            );
            match response.data.attributes.status {
                SubmissionResponseStatus::Accepted => return Ok(true),
                SubmissionResponseStatus::InProgress => (),
                _ => return Ok(false),
            }
            ensure!(
                started.elapsed() < timeout,
                "Apple notarization wait limit reached"
            );
            std::thread::sleep(
                Duration::from_secs(3).min(timeout.saturating_sub(started.elapsed())),
            );
        }
    }

    pub fn log(&self, id: &str) -> Result<serde_json::Value> {
        super::valid_id(id)?;
        let response: SubmissionLogResponse =
            self.api(Method::GET, &format!("/submissions/{id}/logs"), None)?;
        ensure!(
            response.data.id == id,
            "Apple returned a different log submission ID"
        );
        // The developer log is a separate signed download. Do not attach any
        // Apple bearer/password headers to this request or expose its URL.
        json(
            self.http
                .get(response.data.attributes.developer_log_url)
                .send(),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{io::Write, net::TcpListener, thread};
    const ID: &str = "12345678-1234-1234-1234-123456789abc";

    #[test]
    fn checkpoint_failure_prevents_s3_upload_for_either_authentication_mode() {
        let submission: NewSubmissionResponse = serde_json::from_value(serde_json::json!({"data":{"id":ID,"type":"submissions","attributes":{"awsAccessKeyId":"temporary-id","awsSecretAccessKey":"temporary-secret","awsSessionToken":"temporary-session","bucket":"test","object":"test"}},"meta":{}})).unwrap();
        let mut recorded = false;
        let error = Client::upload(Path::new("not-opened.pkg"), submission, &mut |id| {
            assert_eq!(id, ID);
            recorded = true;
            Err(anyhow!("checkpoint unavailable"))
        })
        .unwrap_err();
        assert!(recorded);
        assert!(error.to_string().contains("checkpoint unavailable"));
    }

    fn server(
        responses: impl FnOnce(&str) -> Vec<(u16, String)> + Send + 'static,
    ) -> (String, thread::JoinHandle<Vec<String>>) {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let base = format!("http://{}", listener.local_addr().unwrap());
        let url = base.clone();
        let thread = thread::spawn(move || {
            let mut requests = Vec::new();
            for (status, body) in responses(&url) {
                let (mut stream, _) = listener.accept().unwrap();
                stream
                    .set_read_timeout(Some(Duration::from_secs(3)))
                    .unwrap();
                let mut bytes = Vec::new();
                let mut byte = [0];
                while !bytes.ends_with(b"\r\n\r\n") {
                    stream.read_exact(&mut byte).unwrap();
                    bytes.push(byte[0]);
                }
                let headers = String::from_utf8(bytes.clone()).unwrap();
                let length: usize = headers
                    .lines()
                    .find_map(|l| {
                        l.to_lowercase()
                            .strip_prefix("content-length:")
                            .map(|v| v.trim().parse().unwrap())
                    })
                    .unwrap_or(0);
                let mut body_bytes = vec![0; length];
                stream.read_exact(&mut body_bytes).unwrap();
                bytes.extend(body_bytes);
                requests.push(String::from_utf8(bytes).unwrap());
                let redirect = if status == 302 {
                    "Location: http://127.0.0.1:9/must-not-receive-credentials\r\n"
                } else {
                    ""
                };
                write!(stream, "HTTP/1.1 {status} Test\r\n{redirect}Content-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}", body.len()).unwrap();
            }
            requests
        });
        (base, thread)
    }
    fn client(base: String) -> Client {
        Client {
            http: http_client(false).unwrap(),
            base,
            user: "test@example.invalid".into(),
            password: Zeroizing::new("test-app-specific-password".into()),
            team: "DRTTEST123".into(),
            token: Mutex::new(None),
        }
    }
    #[test]
    fn password_exchange_submission_polling_and_log_download_keep_auth_scoped() {
        let (base, server) = server(|base| {
            vec![
            (200, r#"{"data":{"attributes":{"token":"test-token"}}}"#.into()),
            (200, serde_json::json!({"data":{"id":ID,"type":"submissions","attributes":{"awsAccessKeyId":"temporary-id","awsSecretAccessKey":"temporary-secret","awsSessionToken":"temporary-session","bucket":"test","object":"test"}},"meta":{}}).to_string()),
            (200, serde_json::json!({"data":{"id":ID,"type":"submissions","attributes":{"name":"signed.pkg","createdDate":"2026-12-04","status":"Accepted"}},"meta":{}}).to_string()),
            (200, serde_json::json!({"data":{"id":ID,"type":"logs","attributes":{"developerLogUrl":format!("{base}/signed-log?credential=private")}},"meta":{}}).to_string()),
            (200, serde_json::json!({"jobId":ID,"sha256":"expected","status":"Accepted"}).to_string()),
        ]
        });
        let client = client(base);
        client.authenticate().unwrap();
        let dir = tempfile::tempdir().unwrap();
        let package = dir.path().join("signed.pkg");
        std::fs::write(&package, b"signed package bytes").unwrap();
        let submission = client.create_submission(&package).unwrap();
        assert_eq!(submission.data.id, ID);
        assert!(client.wait(ID, Duration::from_secs(1)).unwrap());
        assert_eq!(client.log(ID).unwrap()["jobId"], ID);
        let requests = server.join().unwrap();
        assert_eq!(requests.len(), 5);
        assert!(requests[0].starts_with("GET /asp "));
        assert!(requests[0].contains(&format!(
            "x-developer-authorization: Basic {}",
            STANDARD.encode("test@example.invalid:test-app-specific-password")
        )));
        assert!(requests[0].contains("x-developer-team-id: DRTTEST123"));
        assert!(requests[1].starts_with("POST /submissions "));
        let body: serde_json::Value =
            serde_json::from_str(requests[1].split("\r\n\r\n").nth(1).unwrap()).unwrap();
        assert_eq!(
            body["sha256"],
            crate::hash::hash_file(&package).unwrap().sha256
        );
        for request in &requests[1..4] {
            assert!(request.contains("authorization: Bearer test-token"));
            assert!(!request.contains("x-developer-authorization"));
        }
        assert!(!requests[4].to_lowercase().contains("authorization:"));
    }
    #[test]
    fn failed_authentication_never_retries_or_exposes_response_secrets() {
        let (base, server) =
            server(|_| vec![(401, "test-app-specific-password secret token".into())]);
        let error = format!("{:#}", client(base).token().unwrap_err());
        assert!(error.contains("HTTP 401"));
        assert!(!error.contains("test-app-specific-password"));
        assert!(!error.contains("secret token"));
        assert_eq!(server.join().unwrap().len(), 1);
    }
    #[test]
    fn authentication_redirects_are_refused_without_forwarding_credentials() {
        let (base, server) = server(|_| vec![(302, "redirect".into())]);
        let error = format!("{:#}", client(base).authenticate().unwrap_err());
        assert!(error.contains("HTTP 302"));
        assert_eq!(server.join().unwrap().len(), 1);
    }
    #[test]
    fn expired_cached_token_is_refreshed_before_polling() {
        let (base, server) = server(|_| {
            vec![
            (200, r#"{"data":{"attributes":{"token":"expired-token"}}}"#.into()),
            (200, r#"{"data":{"attributes":{"token":"fresh-token"}}}"#.into()),
            (200, serde_json::json!({"data":{"id":ID,"type":"submissions","attributes":{"name":"signed.pkg","createdDate":"2026-12-04","status":"Accepted"}},"meta":{}}).to_string()),
        ]
        });
        let mut client = client(base);
        client.authenticate().unwrap();
        client.token.get_mut().unwrap().as_mut().unwrap().created =
            Instant::now() - Duration::from_secs(121);
        assert!(client.wait(ID, Duration::from_secs(1)).unwrap());
        let requests = server.join().unwrap();
        assert_eq!(requests.len(), 3);
        assert!(requests[2].contains("authorization: Bearer fresh-token"));
    }
    #[test]
    fn signed_log_download_errors_do_not_expose_url_or_credentials() {
        let (base, server) = server(|base| {
            vec![
            (200, r#"{"data":{"attributes":{"token":"test-token"}}}"#.into()),
            (200, serde_json::json!({"data":{"id":ID,"type":"logs","attributes":{"developerLogUrl":format!("{base}/download?credential=secret-value")}},"meta":{}}).to_string()),
            (503, "secret response body".into()),
        ]
        });
        let error = format!("{:#}", client(base).log(ID).unwrap_err());
        assert!(error.contains("HTTP 503"));
        assert!(!error.contains("secret"));
        assert!(!error.contains("credential"));
        let requests = server.join().unwrap();
        assert!(!requests[2].to_lowercase().contains("authorization:"));
    }
}
