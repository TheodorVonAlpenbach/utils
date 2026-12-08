#!/bin/bash

## Note! If script does produce unexpected results, please check
## if the encryption key has changed lately.

set -euo pipefail

function printUsage {
    echo "Usage: mysql-from-pseudonym ID_OR_PSEUDONYM [local|utv|preprod|prod]"
    echo "Return id and username for the user matching ID_OR_PSEUDONYM."
    echo "ID_OR_PSEUDONYM is matched against id if purely numeric, otherwise against pseudonym."
    echo ""
    echo "Options:"
    echo "  -v          Verbose mode"
    echo "  -h          Help"
}

verbose=""
function vecho {
if [ -n "$verbose" ]; then
    echo "$*"
fi
}

while getopts "hv" arg; do
    case $arg in
	h)
	    printUsage
	    exit 0
	    ;;
	v)
	    verbose=1
	    ;;
	\?)
	    echo "Run $script -h for help" >&2
	    exit 0
	    ;;
    esac
done
shift $((OPTIND - 1))

vecho "Verbose mode is on"

identifier="${1:-}"
if [ -z "$identifier" ]; then
    printUsage
    exit 0
fi

if [[ "$identifier" =~ ^[0-9]+$ ]]; then
    where_clause="id = $identifier"
else
    where_clause="pseudonym = '$identifier'"
fi
vecho identifier: $identifier
vecho where clause: "$where_clause"

env="${2:-local}"
vecho env: $env

az_env="$env"
key="Zl6o599pCTUXiKHhG9YzZIBEkuV0ESdW" # local key only

if [ "$env" == "utv" ]; then
    az_env="test"
fi
vecho az env: $az_env

if [ "$env" != "local" ]; then
    key=$(az keyvault secret show --vault-name kv-skolen-$az_env --name USERDATA-ENCRYPTION-KEY | jq -r .value)
fi
vecho key: $key

sql="
SELECT
    id,
    CAST(
	AES_DECRYPT(
	    FROM_BASE64(username_encrypted),
	    '$key',
	    NULL,
	    'hkdf'
	) AS CHAR
    ) AS username
FROM user
WHERE $where_clause";
vecho "$sql"

if [ "$env" == "local" ]; then
    mysql -h 127.0.0.1 -P 30100 -u root -pdocker77 ada -e "$sql" --batch --skip-column-names
fi
if [ "$env" == "utv" ]; then
    password=$(op item get --vault "PU - Utviklere" --reveal "MySQL User - PU - UTV" --fields=password)
    mysql -h 127.0.0.1 -P 4306 -u skolentest -p"$password" ada_test -e "$sql" --batch --skip-column-names
fi
if [ "$env" == "preprod" ]; then
    password=$(op item get --vault "PU - Utviklere" --reveal "MySQL User - PU - PreProd" --fields=password)
    mysql -h 127.0.0.1 -P 4306 -u skolenpreprod -p"$password" ada_preprod -e "$sql" --batch --skip-column-names
fi
if [ "$env" == "prod" ]; then
    password=$(op item get --vault "PU - Utviklere" --reveal "MySQL User - PU - Prod" --fields=password)
    mysql -h 127.0.0.1 -P 4306 -u skolenprod -p"$password" ada_prod -e "$sql" --batch --skip-column-names
fi
