// SPDX-License-Identifier: MPL-2.0
//! GitHub API integration

use reqwest::header::{HeaderMap, HeaderValue, ACCEPT, AUTHORIZATION, USER_AGENT};
use secrecy::{ExposeSecret, SecretString};
use serde::{Deserialize, Serialize};
use tracing::{debug, info};

use crate::error::{Error, Result};

/// The only origin the API token is ever sent to when cloning.
const CLONE_ORIGIN: &str = "https://github.com/";

/// Whether the token may be sent to `url`. `origin` ends in `/`, so a
/// prefix match cannot be satisfied by a longer host name or another port.
fn may_send_token(url: &str, origin: &str) -> bool {
    url.starts_with(origin)
}

/// Clone `url`, answering an authentication challenge with `token` only when
/// the URL is under `origin`. Redirects to another host are refused, so the
/// token cannot be carried there. The token is not written to the clone's config.
fn clone_with_token(
    url: &str,
    target: &std::path::Path,
    token: &SecretString,
    origin: &str,
) -> Result<()> {
    let mut offered = false;
    let mut callbacks = git2::RemoteCallbacks::new();
    callbacks.credentials(move |asked, _username, _allowed| {
        // libgit2 asks again after a rejection; without the flag it loops.
        if offered || !may_send_token(asked, origin) {
            return Err(git2::Error::from_str("no credentials for this URL"));
        }
        offered = true;
        git2::Cred::userpass_plaintext("x-access-token", token.expose_secret())
    });

    let mut fetch = git2::FetchOptions::new();
    fetch
        .remote_callbacks(callbacks)
        .follow_redirects(git2::RemoteRedirect::None);
    git2::build::RepoBuilder::new()
        .fetch_options(fetch)
        .clone(url, target)?;
    Ok(())
}

/// GitHub API client
pub struct GitHubClient {
    client: reqwest::Client,
    base_url: String,
    org: String,
    token: SecretString,
}

/// Repository information from GitHub
#[derive(Debug, Deserialize)]
pub struct Repository {
    pub id: u64,
    pub name: String,
    pub full_name: String,
    pub private: bool,
    pub default_branch: String,
    pub clone_url: String,
    pub ssh_url: String,
    pub language: Option<String>,
    pub archived: bool,
    pub disabled: bool,
}

/// Pull request creation request
#[derive(Debug, Serialize)]
pub struct CreatePullRequest {
    pub title: String,
    pub head: String,
    pub base: String,
    pub body: Option<String>,
    pub draft: bool,
}

/// Pull request response
#[derive(Debug, Deserialize)]
pub struct PullRequest {
    pub id: u64,
    pub number: u64,
    pub html_url: String,
    pub state: String,
}

/// Check run creation request
#[derive(Debug, Serialize)]
pub struct CreateCheckRun {
    pub name: String,
    pub head_sha: String,
    pub status: String,
    pub conclusion: Option<String>,
    pub output: Option<CheckRunOutput>,
}

/// Check run output
#[derive(Debug, Serialize)]
pub struct CheckRunOutput {
    pub title: String,
    pub summary: String,
    pub text: Option<String>,
}

/// Issue creation request
#[derive(Debug, Serialize)]
pub struct CreateIssue {
    pub title: String,
    pub body: Option<String>,
    pub labels: Vec<String>,
}

impl GitHubClient {
    /// Create a new GitHub client with a token
    pub fn new(token: &SecretString, org: &str, base_url: Option<&str>) -> Result<Self> {
        let mut headers = HeaderMap::new();
        headers.insert(
            AUTHORIZATION,
            HeaderValue::from_str(&format!("Bearer {}", token.expose_secret()))
                .map_err(|e| Error::GitHub(e.to_string()))?,
        );
        headers.insert(
            ACCEPT,
            HeaderValue::from_static("application/vnd.github+json"),
        );
        headers.insert(
            USER_AGENT,
            HeaderValue::from_static("robot-repo-automaton/0.1.0"),
        );
        headers.insert(
            "X-GitHub-Api-Version",
            HeaderValue::from_static("2022-11-28"),
        );

        let client = reqwest::Client::builder()
            .default_headers(headers)
            .build()
            .map_err(|e| Error::GitHub(e.to_string()))?;

        Ok(GitHubClient {
            client,
            base_url: base_url.unwrap_or("https://api.github.com").to_string(),
            org: org.to_string(),
            token: token.clone(),
        })
    }

    /// List all repositories in the organization
    pub async fn list_repos(&self) -> Result<Vec<Repository>> {
        let mut all_repos = Vec::new();
        let mut page = 1;

        loop {
            let url = format!(
                "{}/orgs/{}/repos?per_page=100&page={}",
                self.base_url, self.org, page
            );
            debug!("Fetching repos page {}", page);

            let response = self
                .client
                .get(&url)
                .send()
                .await?
                .error_for_status()
                .map_err(|e| Error::GitHub(e.to_string()))?;

            let repos: Vec<Repository> = response.json().await?;
            if repos.is_empty() {
                break;
            }

            all_repos.extend(repos);
            page += 1;
        }

        info!("Found {} repositories in {}", all_repos.len(), self.org);
        Ok(all_repos)
    }

    /// Get a specific repository
    pub async fn get_repo(&self, name: &str) -> Result<Repository> {
        let url = format!("{}/repos/{}/{}", self.base_url, self.org, name);

        let response = self
            .client
            .get(&url)
            .send()
            .await?
            .error_for_status()
            .map_err(|e| Error::GitHub(e.to_string()))?;

        let repo: Repository = response.json().await?;
        Ok(repo)
    }

    /// Create a pull request
    pub async fn create_pull_request(
        &self,
        repo: &str,
        pr: CreatePullRequest,
    ) -> Result<PullRequest> {
        let full = format!("{}/{}", self.org, repo);
        crate::registry_guard::check_github_write(
            &full,
            crate::exclusion_registry::Action::CreatePr,
        )?;

        let url = format!("{}/repos/{}/{}/pulls", self.base_url, self.org, repo);

        let response = self
            .client
            .post(&url)
            .json(&pr)
            .send()
            .await?
            .error_for_status()
            .map_err(|e| Error::GitHub(e.to_string()))?;

        let pull_request: PullRequest = response.json().await?;
        info!("Created PR #{} in {}", pull_request.number, repo);
        Ok(pull_request)
    }

    /// Enable auto-merge on a pull request (squash strategy).
    ///
    /// Uses the GitHub GraphQL API because the REST API does not support
    /// enabling auto-merge. The PR will merge automatically once all
    /// required status checks pass.
    pub async fn enable_auto_merge(&self, repo: &str, pr_number: u64) -> Result<()> {
        let full = format!("{}/{}", self.org, repo);
        crate::registry_guard::check_github_write(&full, crate::exclusion_registry::Action::Merge)?;

        // First get the PR node_id via REST (needed for GraphQL mutation)
        let pr_url = format!(
            "{}/repos/{}/{}/pulls/{}",
            self.base_url, self.org, repo, pr_number
        );

        let response = self
            .client
            .get(&pr_url)
            .send()
            .await?
            .error_for_status()
            .map_err(|e| Error::GitHub(e.to_string()))?;

        #[derive(Deserialize)]
        struct PrNodeId {
            node_id: String,
        }

        let pr_info: PrNodeId = response.json().await?;

        // GraphQL mutation to enable auto-merge
        let graphql_url = "https://api.github.com/graphql";

        #[derive(Serialize)]
        struct GraphQLRequest {
            query: String,
        }

        let mutation = GraphQLRequest {
            query: format!(
                r#"mutation {{
                    enablePullRequestAutoMerge(input: {{
                        pullRequestId: "{}",
                        mergeMethod: SQUASH
                    }}) {{
                        pullRequest {{
                            autoMergeRequest {{
                                enabledAt
                            }}
                        }}
                    }}
                }}"#,
                pr_info.node_id
            ),
        };

        let result = self.client.post(graphql_url).json(&mutation).send().await?;

        if result.status().is_success() {
            info!(
                "Enabled auto-merge (squash) on PR #{} in {}",
                pr_number, repo
            );
        } else {
            let status = result.status();
            let body = result.text().await.unwrap_or_default();
            debug!("Auto-merge request returned {}: {}", status, body);
            info!(
                "Auto-merge not available for PR #{} in {} (repo may not have it enabled)",
                pr_number, repo
            );
        }

        Ok(())
    }

    /// Create a check run
    pub async fn create_check_run(&self, repo: &str, check: CreateCheckRun) -> Result<()> {
        let full = format!("{}/{}", self.org, repo);
        crate::registry_guard::check_github_write(
            &full,
            crate::exclusion_registry::Action::CreateCheckRun,
        )?;

        let url = format!("{}/repos/{}/{}/check-runs", self.base_url, self.org, repo);

        self.client
            .post(&url)
            .json(&check)
            .send()
            .await?
            .error_for_status()
            .map_err(|e| Error::GitHub(e.to_string()))?;

        info!("Created check run '{}' in {}", check.name, repo);
        Ok(())
    }

    /// Create an issue
    pub async fn create_issue(&self, repo: &str, issue: CreateIssue) -> Result<u64> {
        let full = format!("{}/{}", self.org, repo);
        crate::registry_guard::check_github_write(
            &full,
            crate::exclusion_registry::Action::CreateIssue,
        )?;

        let url = format!("{}/repos/{}/{}/issues", self.base_url, self.org, repo);

        let response = self
            .client
            .post(&url)
            .json(&issue)
            .send()
            .await?
            .error_for_status()
            .map_err(|e| Error::GitHub(e.to_string()))?;

        #[derive(Deserialize)]
        struct IssueResponse {
            number: u64,
        }

        let created: IssueResponse = response.json().await?;
        info!("Created issue #{} in {}", created.number, repo);
        Ok(created.number)
    }

    /// Clone a repository to a local path
    pub async fn clone_repo(&self, repo: &Repository, target: &std::path::Path) -> Result<()> {
        if target.exists() {
            debug!("Repository already exists at {}", target.display());
            return Ok(());
        }

        info!("Cloning {} to {}", repo.full_name, target.display());

        clone_with_token(&repo.clone_url, target, &self.token, CLONE_ORIGIN)?;

        Ok(())
    }

    /// Get the default branch for a repository
    pub async fn get_default_branch(&self, repo: &str) -> Result<String> {
        let repo_info = self.get_repo(repo).await?;
        Ok(repo_info.default_branch)
    }

    /// Create a new branch
    pub async fn create_branch(&self, repo: &str, branch_name: &str, from_sha: &str) -> Result<()> {
        let full = format!("{}/{}", self.org, repo);
        crate::registry_guard::check_github_write(
            &full,
            crate::exclusion_registry::Action::CreateBranch,
        )?;

        let url = format!("{}/repos/{}/{}/git/refs", self.base_url, self.org, repo);

        #[derive(Serialize)]
        struct CreateRef {
            #[serde(rename = "ref")]
            ref_name: String,
            sha: String,
        }

        let body = CreateRef {
            ref_name: format!("refs/heads/{}", branch_name),
            sha: from_sha.to_string(),
        };

        self.client
            .post(&url)
            .json(&body)
            .send()
            .await?
            .error_for_status()
            .map_err(|e| Error::GitHub(e.to_string()))?;

        info!("Created branch {} in {}", branch_name, repo);
        Ok(())
    }

    /// Get the SHA of a branch
    pub async fn get_branch_sha(&self, repo: &str, branch: &str) -> Result<String> {
        let url = format!(
            "{}/repos/{}/{}/git/ref/heads/{}",
            self.base_url, self.org, repo, branch
        );

        let response = self
            .client
            .get(&url)
            .send()
            .await?
            .error_for_status()
            .map_err(|e| Error::GitHub(e.to_string()))?;

        #[derive(Deserialize)]
        struct RefResponse {
            object: RefObject,
        }
        #[derive(Deserialize)]
        struct RefObject {
            sha: String,
        }

        let ref_info: RefResponse = response.json().await?;
        Ok(ref_info.object.sha)
    }
}

#[cfg(test)]
mod transport_tests {
    /// `clone_repo` fetches GitHub `clone_url`s, which are always `https://`.
    #[test]
    fn libgit2_is_built_with_https() {
        assert!(git2::Version::get().https());
    }
}

#[cfg(test)]
mod clone_auth_tests {
    use super::*;
    use std::io::{BufRead, BufReader, Write};
    use std::net::TcpListener;
    use std::sync::{Arc, Mutex};

    /// A local HTTP server that answers every request with `status` and
    /// records each request's `Authorization` header.
    fn server(status: String) -> (String, Arc<Mutex<Vec<Option<String>>>>) {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let origin = format!(
            "http://127.0.0.1:{}/",
            listener.local_addr().unwrap().port()
        );
        let seen = Arc::new(Mutex::new(Vec::new()));
        let log = Arc::clone(&seen);
        std::thread::spawn(move || {
            for stream in listener.incoming() {
                let mut stream = stream.unwrap();
                let mut auth = None;
                for line in BufReader::new(&stream).lines() {
                    let line = line.unwrap();
                    if line.is_empty() {
                        break;
                    }
                    if let Some((name, value)) = line.split_once(": ") {
                        if name.eq_ignore_ascii_case("authorization") {
                            auth = Some(value.to_string());
                        }
                    }
                }
                log.lock().unwrap().push(auth);
                let reply =
                    format!("HTTP/1.1 {status}\r\nContent-Length: 0\r\nConnection: close\r\n\r\n");
                stream.write_all(reply.as_bytes()).unwrap();
            }
        });
        (origin, seen)
    }

    const CHALLENGE: &str = "401 Unauthorized\r\nWWW-Authenticate: Basic realm=\"t\"";

    fn try_clone(url: &str, allowed_origin: &str) -> String {
        let dir = tempfile::TempDir::new().unwrap();
        let token = SecretString::from("s3cret".to_string());
        clone_with_token(url, &dir.path().join("c"), &token, allowed_origin)
            .unwrap_err()
            .to_string()
    }

    #[test]
    fn token_is_offered_once_to_the_allowed_origin() {
        let (origin, seen) = server(CHALLENGE.to_string());
        let error = try_clone(&format!("{origin}o/r.git"), &origin);
        // What a Basic header for the dummy token looks like, built rather than
        // written out so scanners do not mistake it for a real credential.
        let basic = reqwest::Client::new()
            .get(&origin)
            .basic_auth("x-access-token", Some("s3cret"))
            .build()
            .unwrap()
            .headers()[AUTHORIZATION]
            .to_str()
            .unwrap()
            .to_string();
        assert_eq!(*seen.lock().unwrap(), vec![None, Some(basic)]);
        assert!(!error.contains("s3cret"), "{error}");
    }

    #[test]
    fn token_is_not_sent_to_another_origin() {
        let (origin, seen) = server(CHALLENGE.to_string());
        try_clone(&format!("{origin}o/r.git"), CLONE_ORIGIN);
        assert_eq!(*seen.lock().unwrap(), vec![None]);
    }

    #[test]
    fn redirects_are_not_followed() {
        let (other, other_seen) = server(CHALLENGE.to_string());
        // libgit2 compares host names, not ports, so use a different name.
        let other = other.replace("127.0.0.1", "localhost");
        let (origin, _) = server(format!(
            "301 Moved Permanently\r\nLocation: {other}o/r.git/info/refs?service=git-upload-pack"
        ));
        try_clone(&format!("{origin}o/r.git"), &origin);
        assert!(other_seen.lock().unwrap().is_empty());
    }

    #[test]
    fn only_the_github_https_origin_is_trusted() {
        assert!(may_send_token("https://github.com/o/r.git", CLONE_ORIGIN));
        for url in [
            "http://github.com/o/r.git",
            "https://github.com.example.invalid/o/r.git",
            "https://github.com@example.invalid/o/r.git",
            "https://github.com:8443/o/r.git",
            "https://example.invalid/https://github.com/",
        ] {
            assert!(!may_send_token(url, CLONE_ORIGIN), "{url}");
        }
    }
}
