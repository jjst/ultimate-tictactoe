#!/usr/bin/env bash
# Run once as an administrator of the existing Cloud Run project.
set -euo pipefail

project=$(gcloud config get-value project)
number=$(gcloud projects describe "$project" --format='value(projectNumber)')
if [[ "$number" != 444118021172 ]]; then
  echo "Select the production project (444118021172) before continuing." >&2
  exit 1
fi

pool=tictactoe-actions
deployer="tictactoe-deployer@$project.iam.gserviceaccount.com"
runtime="ultimate-tictactoe-server@$project.iam.gserviceaccount.com"

gcloud services enable iamcredentials.googleapis.com sts.googleapis.com --project="$project"
gcloud iam service-accounts create tictactoe-deployer --project="$project"
for role in run.sourceDeveloper serviceusage.serviceUsageConsumer; do
  gcloud projects add-iam-policy-binding "$project" --condition=None \
    --member="serviceAccount:$deployer" --role="roles/$role"
done
gcloud iam service-accounts add-iam-policy-binding "$runtime" --project="$project" \
  --member="serviceAccount:$deployer" --role=roles/iam.serviceAccountUser

gcloud iam workload-identity-pools create "$pool" --location=global --project="$project"
gcloud iam workload-identity-pools providers create-oidc github \
  --project="$project" --location=global --workload-identity-pool="$pool" \
  --issuer-uri=https://token.actions.githubusercontent.com \
  --attribute-mapping='google.subject=assertion.sub,attribute.repository_id=assertion.repository_id' \
  --attribute-condition="assertion.repository_id == '61660967' && assertion.repository == 'jjst/ultimate-tictactoe' && assertion.ref == 'refs/heads/master' && assertion.event_name == 'push' && assertion.workflow_ref == 'jjst/ultimate-tictactoe/.github/workflows/server.yml@refs/heads/master'"

gcloud iam service-accounts add-iam-policy-binding "$deployer" --project="$project" \
  --role=roles/iam.workloadIdentityUser \
  --member="principalSet://iam.googleapis.com/projects/$number/locations/global/workloadIdentityPools/$pool/attribute.repository_id/61660967"

echo "Set the GitHub Actions repository variable GCP_PROJECT_ID to $project"
