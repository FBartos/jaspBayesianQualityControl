import QtQuick
import JASP.Controls

RadioButtonGroup
{
	property string baseName
	property bool allowCombined: true
	onAllowCombinedChanged: if (!allowCombined) separatePanels.checked = true
	name: baseName + "Layout"
	title: qsTr("Layout")
	info: qsTr("Layout used for both plots in this section.")

	RadioButton
	{
		id: separatePanels
		value: "multiplePanels"
		label: qsTr("One plot per metric")
		checked: true
	}
	RadioButton
	{
		value: "singlePanel"
		enabled: allowCombined
		label: qsTr("All metrics in one plot")
	}
}
