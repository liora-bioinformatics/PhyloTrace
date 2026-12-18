#!/bin/bash
# Reverts what install_phylotrace.sh set up. Miniconda itself is left alone:
# it may predate PhyloTrace or be used by other environments.
SCRIPT_DIR=$( cd -- "$( dirname -- "${BASH_SOURCE[0]}" )" &> /dev/null && pwd )

echo "PhyloTrace uninstaller"
echo ""

# Locate conda the same way the installer does.
if ! command -v conda >/dev/null 2>&1; then
    for candidate in "$HOME/miniconda3" "$HOME/anaconda3"; do
        if [ -f "$candidate/etc/profile.d/conda.sh" ]; then
            # shellcheck disable=SC1091
            . "$candidate/etc/profile.d/conda.sh"
            break
        fi
    done
fi

if command -v conda >/dev/null 2>&1; then
    eval "$("$(conda info --base)/bin/conda" shell.bash hook)"
    if conda env list | grep -qw "PhyloTrace"; then
        echo "Removing conda environment PhyloTrace ..."
        conda deactivate 2>/dev/null
        conda env remove -n PhyloTrace -y
    else
        echo "Conda environment PhyloTrace not found, skipping."
    fi
else
    echo "Conda not found, skipping environment removal."
fi

echo "Removing desktop entry and icons ..."
rm -f "$HOME/.local/share/applications/PhyloTrace.desktop"
for size in 48x48 64x64 256x256 512x512 scalable; do
    rm -f "$HOME/.local/share/icons/hicolor/$size/apps/PhyloTrace_flat.png"
done
gtk-update-icon-cache -f "$HOME/.local/share/icons/hicolor/" 2>/dev/null || true
update-desktop-database "$HOME/.local/share/applications" 2>/dev/null || true

rm -f "$SCRIPT_DIR/run_phylotrace.sh"

# App state (state.json) and logs. Your local database lives wherever you chose
# in the app and is never touched here.
if [ -d "$HOME/.local/share/phylotrace" ]; then
    read -r -p "Also delete app settings and logs in $HOME/.local/share/phylotrace? [y/N] " answer
    if [[ "$answer" =~ ^[Yy]$ ]]; then
        rm -rf "$HOME/.local/share/phylotrace"
        echo "Removed $HOME/.local/share/phylotrace"
    else
        echo "Kept $HOME/.local/share/phylotrace"
    fi
fi

echo ""
echo "PhyloTrace uninstalled. The source folder $SCRIPT_DIR was not deleted;"
echo "remove it manually if you no longer need it."
