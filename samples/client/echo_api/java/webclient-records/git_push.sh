#!/bin/sh
# ref: https://help.github.com/articles/adding-an-existing-project-to-github-using-the-command-line/
#
# Usage example: /bin/sh ./git_push.sh wing328 openapi-petstore-perl "minor update" "gitlab.com"

git_user_id=$1
git_repo_id=$2
release_note=$3
git_host=$4

if [ -z "${git_host}" ]; then
    git_host="github.com"
    echo "[INFO] No command line input provided. Set \${git_host} to ${git_host}"
fi

if [ -z "${git_user_id}" ]; then
    git_user_id="GIT_USER_ID"
    echo "[INFO] No command line input provided. Set \${git_user_id} to ${git_user_id}"
fi

if [ -z "${git_repo_id}" ]; then
    git_repo_id="GIT_REPO_ID"
    echo "[INFO] No command line input provided. Set \${git_repo_id} to ${git_repo_id}"
fi

if [ -z "${release_note}" ]; then
    release_note="Minor update"
    echo "[INFO] No command line input provided. Set \${release_note} to ${release_note}"
fi

# Initialize the local directory as a Git repository
git init

# Adds the files in the local repository and stages them for commit.
git add .

# Commits the tracked changes and prepares them to be pushed to a remote repository.
git commit -m "${release_note}"

# Sets the new remote
if ! git remote get-url origin >/dev/null 2>&1; then
    if [ -z "${GIT_TOKEN:-}" ]; then
        echo "[INFO] \${GIT_TOKEN} (environment variable) is not set. Using the git credential in your environment."
    fi
    git remote add origin "https://${git_host}/${git_user_id}/${git_repo_id}.git"
fi

# Remove credentials written by earlier versions, preserving the existing repository path.
git_credential_username="${git_user_id}"
origin_url=$(git config --get remote.origin.url)
case "$origin_url" in
    https://*)
        origin_authority=${origin_url#https://}
        origin_authority=${origin_authority%%/*}
        case "$origin_authority" in
            *:?*@"${git_host}")
                if [ -z "${GIT_TOKEN:-}" ]; then
                    # Let Git decode URL userinfo without consulting helpers or prompting.
                    origin_credentials=$(printf 'url=%s\n\n' "$origin_url" |
                        GIT_TERMINAL_PROMPT=0 git -c credential.helper= credential fill) || exit $?
                    while IFS= read -r credential; do
                        case "$credential" in
                            username=*) git_credential_username=${credential#username=} ;;
                            password=*) GIT_TOKEN=${credential#password=} ;;
                        esac
                    done <<EOF
$origin_credentials
EOF
                    unset origin_credentials credential
                    export GIT_TOKEN
                fi
                origin_path=${origin_url#https://}
                origin_path=${origin_path#"$origin_authority"}
                git remote set-url origin "https://${git_host}${origin_path}" || exit $?
                ;;
        esac
        ;;
esac

# Keep credentials scoped to this HTTPS host and this command, without storing them in the remote URL.
git_with_credentials() {
    if [ -n "${GIT_TOKEN:-}" ]; then
        # Expand the token only inside Git's helper, never in command arguments.
        # shellcheck disable=SC2016
        git -c "credential.https://${git_host}.helper=" \
            -c "credential.https://${git_host}.username=${git_credential_username}" \
            -c "credential.https://${git_host}.helper="'!f() { if [ "$1" = get ]; then printf "password=%s\n" "$GIT_TOKEN"; fi; }; f' "$@"
    else
        git "$@"
    fi
}

git_with_credentials pull origin master

# Pushes the changes in the local repository up to the remote repository
echo "Git pushing to https://${git_host}/${git_user_id}/${git_repo_id}.git"
git_with_credentials push origin master
