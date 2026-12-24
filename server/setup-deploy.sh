#!/usr/bin/env bash
# Run as an administrator of the existing Cloud Run project. Safe to run again.
set -euo pipefail

project=$(gcloud config get-value project)
number=$(gcloud projects describe "$project" --format='value(projectNumber)')
if [[ "$number" != 444118021172 ]]; then
  echo "Select the production project (444118021172) before continuing." >&2
  exit 1
fi

pool=tictactoe-actions
deployer="tictactoe-deployer@$project.iam.gserviceaccount.com"
builder="tictactoe-builder@$project.iam.gserviceaccount.com"
runtime="ultimate-tictactoe-server@$project.iam.gserviceaccount.com"

# A new service account can take a few seconds to be usable in policies.
retry() {
  local attempt
  for attempt in 1 2 3 4 5; do
    "$@" && return
    echo "Attempt $attempt failed." >&2
    sleep 5
  done
  return 1
}

ensure_account() {
  gcloud iam service-accounts describe "$1@$project.iam.gserviceaccount.com" \
    --project="$project" >/dev/null 2>&1 ||
    gcloud iam service-accounts create "$1" --project="$project"
}

grant_project_role() {
  retry gcloud projects add-iam-policy-binding "$project" --condition=None \
    --member="serviceAccount:$1" --role="$2" --format=none
}

gcloud services enable iamcredentials.googleapis.com sts.googleapis.com --project="$project"

ensure_account tictactoe-deployer
ensure_account tictactoe-builder
grant_project_role "$deployer" roles/run.sourceDeveloper
grant_project_role "$deployer" roles/serviceusage.serviceUsageConsumer
# Builds run code from the repository. Without this account they would use the
# default compute account, which can edit the whole project.
grant_project_role "$builder" roles/run.builder
for account in "$runtime" "$builder"; do
  retry gcloud iam service-accounts add-iam-policy-binding "$account" --project="$project" \
    --member="serviceAccount:$deployer" --role=roles/iam.serviceAccountUser --format=none
done

gcloud iam workload-identity-pools describe "$pool" --location=global \
  --project="$project" >/dev/null 2>&1 ||
  gcloud iam workload-identity-pools create "$pool" --location=global --project="$project"

# Updating an existing provider applies changes made to the condition below.
if gcloud iam workload-identity-pools providers describe github --location=global \
  --workload-identity-pool="$pool" --project="$project" >/dev/null 2>&1; then
  action=update-oidc
else
  action=create-oidc
fi
retry gcloud iam workload-identity-pools providers "$action" github \
  --project="$project" --location=global --workload-identity-pool="$pool" \
  --issuer-uri=https://token.actions.githubusercontent.com \
  --attribute-mapping='google.subject=assertion.sub,attribute.repository_id=assertion.repository_id' \
  --attribute-condition="assertion.repository_id == '61660967' && assertion.repository == 'jjst/ultimate-tictactoe' && assertion.ref == 'refs/heads/master' && assertion.event_name == 'push' && assertion.workflow_ref == 'jjst/ultimate-tictactoe/.github/workflows/server.yml@refs/heads/master'"

retry gcloud iam service-accounts add-iam-policy-binding "$deployer" --project="$project" \
  --role=roles/iam.workloadIdentityUser --format=none \
  --member="principalSet://iam.googleapis.com/projects/$number/locations/global/workloadIdentityPools/$pool/attribute.repository_id/61660967"

echo "Set the GitHub Actions repository variable GCP_PROJECT_ID to $project"
