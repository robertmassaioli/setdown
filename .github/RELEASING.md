# Releasing to Hackage

Publishing a GitHub Release triggers `.github/workflows/publish-hackage.yml`
when the workflow is present on the default branch. The release tag must be
`v<version>` and match the `version` field in `setdown.cabal`. The workflow
rejects GitHub prereleases, checks the version match, builds and tests the
tagged source, creates its source distribution, and publishes that exact
version to Hackage.

For a release whose tag predates this workflow, run it manually from the
default branch with the existing stable release tag as its `release_tag`
input. It performs the same checks before publishing.

## Configure the Hackage credential

1. Create an upload token in your Hackage account settings. Use a Hackage
   token, not your account password. Give it only the upload access needed for
   this package, if Hackage offers that scope when creating the token.
2. In the GitHub repository, open **Settings → Environments** and create an
   environment named `hackage`.
3. In that environment, add an environment secret named `HACKAGE_TOKEN` and
   paste the Hackage token as its value. Do not commit the token or put it in a
   workflow file.
4. Optionally configure required reviewers for the `hackage` environment. The
   publish job will wait for approval before it receives the environment
   secret.

The workflow exposes `HACKAGE_TOKEN` only to the final upload step. It writes
the token to a mode-600 Cabal config file in the runner's temporary directory,
uses that file for the upload, and removes it when the step ends. The token is
not written to the repository or printed in logs.

## Publish a release

Update `setdown.cabal` and commit and push the new version. Create and publish
a GitHub Release using the matching tag, such as `v0.2.2.0` for
`setdown.cabal` version `0.2.2.0`. The workflow stops if the tag and package
version differ, and publishes the package directly to Hackage after the build
and tests pass. Published Hackage versions cannot be replaced, so use the
GitHub environment approval option if you want a manual gate.
