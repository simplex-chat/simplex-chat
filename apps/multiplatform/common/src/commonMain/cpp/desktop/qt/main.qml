import QtQuick

Item {
    function focusEdge(edge) {
        if (edge !== 0)
            bridge.tabOut(edge === 1)
    }
}
