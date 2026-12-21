// -----------------------------------------------------------------------------
// EGAnetLab
// A jamovi module for Exploratory Graph Analysis and evidence-based
// methodological decision support on dimensional structure.
//
// Copyright (C) 2026 Arquímedes De León Chacón Chacón
//
// This file is part of EGAnetLab, licensed under the GNU General Public
// License, version 3 or later. See https://www.gnu.org/licenses/.
// -----------------------------------------------------------------------------

// Node groups: give every group a default name ("Group 2", ...) when the
// user adds it, as jamovi's own CFA does.
// ES: Grupos de nodos: da a cada grupo un nombre por defecto ("Grupo 2",
// ...) cuando el usuario lo agrega, como hace el CFA de jamovi.

const events = {

    onGroupsChanged: function(ui) {
        ui.nodeGroups.applyToItems(0, (item, index) => {
            let value = item.controls[0].value();
            if ( ! value || value.trim() === '')
                item.controls[0].setValue(_('Group {0}').replace('{0}', index + 1));
        });
    }
};

module.exports = events;
