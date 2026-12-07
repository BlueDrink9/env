#!/usr/bin/env bash
source "$DOTFILES_DIR/shell/script_functions.sh"
installID="Swhkd"
scriptDir="$($SCRIPTDIR_CMD)"
installText="include ${scriptDir}/swhkdrc"
configDir="${XDG_CONFIG_HOME:-$HOME/.config}/swhkd"
baseRC="${configDir}/swhkdrc"

eval "$(cat <<END
do${installID}() {
    printErr "Enabling swhkd config..."
    mkdir -p "${configDir}"
    touch "${baseRC}"
    addTextIfAbsent "${installText}" "${baseRC}"
    chmod u+x "${DOTFILES_DIR}/shell/scripts/tessellate-ctl"
}
END
)"

eval "$(cat <<END
undo${installID}() {
    sed -i "s|.*${installText}.*||g" "${baseRC}"
}
END
)"

# If directly run instead of sourced, do all
if [ ! "${BASH_SOURCE[0]}" != "${0}" ]; then
    do${installID}
fi
