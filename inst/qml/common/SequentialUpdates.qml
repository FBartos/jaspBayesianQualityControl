import QtQuick
import JASP.Controls

RadioButtonGroup
{
	property string baseName
	name: baseName + "SequentialUpdates"
	title: qsTr("Sequential updates")
	info: qsTr("Each update refits the model to all observations up to that point. With one bin, there is one update using all observations. With multiple bins or observations added per bin, updates start with the first 3 observations and always include all observations in the final update.")

	RadioButton
	{
		value: "bins"
		label: qsTr("Bins")
		checked: true
		childrenOnSameRow: true
		IntegerField
		{
			name: baseName + "SequentialUpdatesBinsValue"
			defaultValue: 5
			min: 1
		}
	}

	RadioButton
	{
		value: "observationsPerBin"
		label: qsTr("Observations per bin")
		info: qsTr("Number of observations added between consecutive updates, starting after the first 3 observations.")
		childrenOnSameRow: true
		IntegerField
		{
			name: baseName + "SequentialUpdatesObservationsPerBinValue"
			defaultValue: 10
			min: 1
		}
	}

	RadioButton
	{
		value: "perObservation"
		label: qsTr("Per observation")
	}
}
