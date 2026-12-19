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

# Remove legacy HTTPS userinfo from all local fetch and push URLs, preserving their destinations.
git_credential_enabled=false
OPENAPI_GIT_USERNAME="${git_user_id}"
if [ -n "${GIT_TOKEN:-}" ]; then
    git_credential_enabled=true
fi
git_credential_explicit=$git_credential_enabled
git_credential_conflict=false
for origin_key in remote.origin.url remote.origin.pushurl; do
    origin_urls=$(git config --local --get-all "$origin_key") || continue
    origin_new_urls=
    origin_changed=false
    while IFS= read -r origin_url; do
        clean_url=$origin_url
        case "$origin_url" in
            https://*)
                origin_authority=${origin_url#https://}
                origin_authority=${origin_authority%%/*}
                case "$origin_authority" in
                    *@*)
                        origin_host=${origin_authority##*@}
                        origin_path=${origin_url#https://}
                        origin_path=${origin_path#"$origin_authority"}
                        clean_url="https://${origin_host}${origin_path}"
                        origin_changed=true
                        # Git's URL matching handles hostname case and default ports; never reuse credentials on another host.
                        if [ "$git_credential_explicit" = false ] &&
                                [ "$(git -c "openapi.https://${git_host}.credentials=true" config --get-urlmatch openapi.credentials "$clean_url")" = true ]; then
                            origin_userinfo=${origin_authority%@*}
                            # Decode with Git. A token-only URL needs an explicit empty password to avoid prompting.
                            origin_request="url=$origin_url"
                            case "$origin_userinfo" in
                                *:*) ;;
                                *) origin_request="$origin_request
password=" ;;
                            esac
                            if origin_credentials=$(printf 'url=%s\n\n' "$origin_url" |
                                    GIT_ASKPASS='' SSH_ASKPASS='' GIT_TERMINAL_PROMPT=0 git credential fill 2>/dev/null) ||
                                    origin_credentials=$(printf '%s\n\n' "$origin_request" |
                                    GIT_TERMINAL_PROMPT=0 git -c credential.helper= credential fill 2>/dev/null); then
                                origin_username=
                                origin_password=
                                while IFS= read -r credential; do
                                    case "$credential" in
                                        username=*) origin_username=${credential#username=} ;;
                                        password=*) origin_password=${credential#password=} ;;
                                    esac
                                done <<EOF
$origin_credentials
EOF
                                if [ "$git_credential_enabled" = true ] &&
                                        { [ "$OPENAPI_GIT_USERNAME" != "$origin_username" ] || [ "${GIT_TOKEN:-}" != "$origin_password" ]; }; then
                                    git_credential_conflict=true
                                else
                                    OPENAPI_GIT_USERNAME=$origin_username
                                    GIT_TOKEN=$origin_password
                                    git_credential_enabled=true
                                fi
                            fi
                        fi
                        ;;
                esac
                ;;
        esac
        if [ -z "$origin_new_urls" ]; then
            origin_new_urls=$clean_url
        else
            origin_new_urls="$origin_new_urls
$clean_url"
        fi
    done <<EOF
$origin_urls
EOF
    if [ "$origin_changed" = true ]; then
        origin_action=--replace-all
        while IFS= read -r clean_url; do
            git config --local "$origin_action" "$origin_key" "$clean_url" || exit $?
            origin_action=--add
        done <<EOF
$origin_new_urls
EOF
    fi
done
unset origin_urls origin_url origin_authority origin_userinfo origin_request origin_credentials origin_username origin_password credential
if [ "$git_credential_conflict" = true ]; then
    echo "[ERROR] Conflicting legacy credentials were removed. Configure your credential helper or set GIT_TOKEN." >&2
    exit 1
fi

# Keep credentials scoped to the configured HTTPS host and this command, never in command arguments.
git_with_credentials() {
    if [ "$git_credential_enabled" = true ]; then
        export GIT_TOKEN OPENAPI_GIT_USERNAME
        # shellcheck disable=SC2016
        git -c "credential.https://${git_host}.helper=" \
            -c "credential.https://${git_host}.helper="'!f() { if [ "$1" = get ]; then printf "username=%s\npassword=%s\n" "$OPENAPI_GIT_USERNAME" "$GIT_TOKEN"; fi; }; f' "$@"
    else
        git "$@"
    fi
}

git_with_credentials pull origin master

# Pushes the changes in the local repository up to the remote repository
echo "Git pushing to origin"
git_with_credentials push origin master
