//
// Copyright (C) 2013-2018 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//
import QtQuick
import QtQuick.Layouts
import JASP
import JASP.Controls


Group
{
	id: root
	property	string	baseName: "priorAndPosteriorInferencePosteriorDistribution"
	property	string	baseLabel: qsTr("Posterior distribution")
	property string plotInfo: qsTr("Display the distribution or sequential estimates, with the selected annotations.")
	property bool hasMode: true
	property bool pointEstimateChecked: false
	property	bool	hasPrior: 		true
	property	bool	hasEstimate: 	true
	property	bool	hasCi: 			true
	property	bool	hasInterval: 		false
	property bool showIntervalBounds: true
	property bool showPpmIntervalBounds: false

	readonly property alias checked:	mainCheckBox.checked

	CheckBox
	{
		id:							mainCheckBox
		name: 						baseName
		label: 						baseLabel
		info: root.plotInfo

		// Keep plot-specific options together below the plot checkbox
		Group
		{

			columns: 					1

			// Group so point estimate and CI options are shown in a single column
			Group
			{
				enabled:			hasEstimate || hasCi
				visible:			hasEstimate || hasCi

				CheckBox
				{
					enabled:			hasEstimate
					visible:			hasEstimate
					label:				qsTr("Point estimate")
					info: qsTr("Show the selected point estimate on the plot.")
					name:				baseName + "PointEstimate"
					checked: root.pointEstimateChecked
					childrenOnSameRow:	true

					DropDown
					{
						name:	baseName + "PointEstimateType"
						label:	""
						values: root.hasMode
							? [{label: qsTr("mean"), value: "mean"}, {label: qsTr("median"), value: "median"}, {label: qsTr("mode"), value: "mode"}]
							: [{label: qsTr("mean"), value: "mean"}, {label: qsTr("median"), value: "median"}]
					}
				}

				// Group so CI checkbox and options are shown in a single column (with subgroup so CI options are indented)
				Group
				{
					enabled:			hasCi
					visible:			hasCi

					columns: 1
					CheckBox
					{
						name:				baseName + "Ci"
						label:				qsTr("CI")
						info: qsTr("Show a central interval, a shortest contiguous credible interval (HPD), or a custom interval.")
						id:					posteriorPlotIndividualCI
						childrenOnSameRow:	true

						DropDown
						{
							name:		baseName + "CiType"
							label:		""
							id:			posteriorPlotIndividualType
							values:		[
								{label: qsTr("central"),				value: "central"},
								{label: qsTr("HPD"),					value: "HPD"},
								{label: qsTr("custom"),					value: "custom"}
							]
						}
					}

					Group
					{
						columns: 2
						indent: true
						enabled:		posteriorPlotIndividualCI.checked

						CIField
						{
							visible:		posteriorPlotIndividualType.currentValue === "central" || posteriorPlotIndividualType.currentValue === "HPD"
							name:			baseName + "CiMass"
							label:			qsTr("Mass")
							info: qsTr("Probability contained in the interval.")
							fieldWidth:		50
						}

						DoubleField
						{
							visible:		posteriorPlotIndividualType.currentValue === "custom"
							name:			baseName + "CiLower"
							label:			qsTr("Lower")
							id:				plotsPosteriorLower
							max: plotsPosteriorUpper.value
							fieldWidth:		50
							defaultValue:	0
							negativeValues: true
							inclusive:		JASP.MinMax
						}

						DoubleField
						{
							visible:		posteriorPlotIndividualType.currentValue === "custom"
							name:			baseName + "CiUpper"
							label:			qsTr("Upper")
							id:				plotsPosteriorUpper
							min: plotsPosteriorLower.value
							fieldWidth:		50
							defaultValue:	1
							negativeValues: true
							inclusive:		JASP.MinMax
						}

					}
				}
			}

			Group
			{
				enabled:			hasInterval && showIntervalBounds
				visible:			hasInterval && showIntervalBounds

				title:		qsTr("Capability index interval")
				info: qsTr("Calculate the probability that each selected capability index lies between these bounds, including both endpoints.")

				columns: 2
				FormulaField
				{
					name:				baseName + "IntervalLower"
					label:				qsTr("Lower")
					id:					intervalLower
					fieldWidth:			50
					defaultValue:		0.0
					max:				intervalUpper.realValue
				}

				FormulaField
				{
					name:				baseName + "IntervalUpper"
					label:				qsTr("Upper")
					id:					intervalUpper
					fieldWidth:			50
					defaultValue:		1.0
					min:				intervalLower.realValue

				}
			}

			Group
			{
				title: qsTr("PPM interval")
				columns: 2
				visible: hasInterval && showPpmIntervalBounds && mainCheckBox.checked
				enabled: visible
				info: qsTr("At each update, calculate the probability that PPM is within these bounds, including both endpoints. Enter values between 0 and 1,000,000 PPM.")

				DoubleField
				{
					id: ppmLower
					name: baseName + "PpmLower"
					isBound: hasInterval
					label: qsTr("Lower")
					info: qsTr("Smallest PPM in the interval. Use zero to include all values up to the upper bound.")
					defaultValue: 0
					min: 0
					max: ppmUpper.value
					decimals: 9
					fieldWidth: 105
				}

				DoubleField
				{
					id: ppmUpper
					name: baseName + "PpmUpper"
					isBound: hasInterval
					label: qsTr("Upper")
					info: qsTr("Largest PPM in the interval.")
					defaultValue: 2700
					min: ppmLower.value
					max: 1000000
					decimals: 9
					fieldWidth: 105
				}
			}

			CheckBox
			{
				enabled:	hasPrior
				visible:	hasPrior
				name:		baseName + "ShowPriorDistribution"
				label:		qsTr("Show prior distribution")
				info: qsTr("Overlay the prior distribution as a dashed line for comparison with the posterior distribution.")
				checked:	false
			}
		}
	}
}
