// Copyright (C) 2013-2018 University of Amsterdam
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//

import QtQuick
import QtQuick.Layouts
import JASP
import JASP.Controls

import "./common" as Common
import "./common/ProcessCriteriaConversion.js" as CriteriaConversion

Form
{
	id: capabilityForm
	columns:	 2

	info: qsTr("Estimate process capability from the measurement distribution. Parts per million (PPM) reports the expected number of measurements outside the specification limits per million. PPM value axes use a base-10 logarithmic scale with labels in PPM. Densities are expressed per log10 unit, and probability mass at or below 0.000001 PPM is marked at the display floor. Tables and interval calculations use the original values.")
	infoBottom: qsTr("The default PPM bounds follow Table 1 in [Pearn, W. L., & Wu, C.-W. (2005). Process capability assessment for index Cpk based on Bayesian approach. Metrika, 61, 221–234.](https://doi.org/10.1007/s001840400333)")

	readonly property int selectedMetricCount: [metricCp, metricCpu, metricCpl, metricCpk, metricCpc, metricCpm, metricPPM]
		.filter(metric => metric.checked).length
	readonly property bool mixedPpm: metricPPM.checked && selectedMetricCount > 1

	VariablesForm
	{
		preferredHeight: jaspTheme.defaultVariablesFormHeight / 2
		id:									availableVariables

		AvailableVariablesList
		{
			name:							"availableVariables"
		}

		AssignedVariablesList
		{
			name:							"measurement"
			title:							qsTr("Measurement")
			id:								measurement
			allowedColumns:					["scale"]
			singleVariable:					true
		}
	}


	Group
	{
		Layout.alignment: Qt.AlignTop

		Group
		{
			title: qsTr("Capability Specification")

			FormulaField
			{
				name: "capabilitySpecificationLowerLimit"
				label: qsTr("Lower limit")
				defaultValue: ""
				inputType: "string"
				parseDefaultValue: false
				info: qsTr("Lower acceptable process value. Leave empty until the specification is known.")
			}

			FormulaField
			{
				name: "capabilitySpecificationTargetValue"
				label: qsTr("Target value")
				defaultValue: ""
				inputType: "string"
				parseDefaultValue: false
				info: qsTr("Desired process value. Leave empty until the target is known.")
			}

			FormulaField
			{
				name: "capabilitySpecificationUpperLimit"
				label: qsTr("Upper limit")
				defaultValue: ""
				inputType: "string"
				parseDefaultValue: false
				info: qsTr("Upper acceptable process value. Leave empty until the specification is known.")
			}
		}

	}

	Group
	{
		Layout.alignment: Qt.AlignTop
		Layout.leftMargin: jaspTheme.contentMargin

		Group
		{
			DropDown
			{
				name: "dataDistribution"
				id: dataDistribution
				label: qsTr("Data distribution")
				info: qsTr("Distribution of the process measurements.")
				values: [
					{ label: qsTr("Normal"),	value: "normal" },
					{ label: qsTr("Student-t"), value: "studentT" }
				]
			}

			DropDown
			{
				name: "priorDistribution"
				id: priorDistribution
				label: qsTr("Prior distribution")
				info: qsTr("Use the package default, a unit information prior, Jeffreys priors, or custom priors. The default is the DCSI prior for every estimation method. For Student-t data, the degrees of freedom use their default prior under the DCSI and unit information priors.")
				values: [
					{ label: qsTr("Default (DCSI)"),		value: "default" },
					{ label: qsTr("Unit information"),		value: "unitInformation" },
					{ label: qsTr("Jeffreys"),				value: "jeffreys" },
					{ label: qsTr("Custom"), value: "custom" }
				]
			}

			DoubleField
			{
				name: "priorDistributionUnitInformationValue"
				visible: priorDistribution.currentValue === "unitInformation"
				label: qsTr("Units of information")
				defaultValue: 1
				min: 0
				inclusive: JASP.None
				decimals: 3
				info: qsTr("Information weight for the unit information prior. One reproduces the unit information prior; larger values strengthen it and values between zero and one weaken it.")
			}
		}

		CheckBox
		{
			name: "timeSeriesPlot"
			label: qsTr("Time series plot")
			checked: false
			info: qsTr("Show a standalone plot of the measurements in observation order. Dashed lines mark any specification limits and target you enter.")

			RadioButtonGroup
			{
				name: "timeSeriesPlotType"
				title: qsTr("Display")
				radioButtonsOnSameRow: true
				info: qsTr("Show points, a line, or both for the measurements.")

				RadioButton { value: "points"; label: qsTr("Points") }
				RadioButton { value: "line";   label: qsTr("Line") }
				RadioButton { value: "both";   label: qsTr("Both"); checked: true }
			}

			RadioButtonGroup
			{
				name: "timeSeriesPlotDistribution"
				title: qsTr("Side distribution")
				radioButtonsOnSameRow: true
				info: qsTr("Show a density or histogram of the measurements beside the time series, aligned to the measurement axis.")

				RadioButton { value: "density";   label: qsTr("Density") }
				RadioButton { value: "histogram"; label: qsTr("Histogram") }
				RadioButton { value: "none";      label: qsTr("None"); checked: true }
			}
		}
	}

	Group
	{
		Layout.columnSpan: capabilityForm.columns
		title: qsTr("Process Criteria")
		info: qsTr("Set the cutoffs for the process classifications used in tables and plots. Higher capability indices and lower PPM indicate better capability. A value exactly on a cutoff belongs to the better classification. The default cutoffs follow Pearn and Wu (2005).")

		DropDown
		{
			id: criteriaBoundInput
			name: "processCriteriaBoundInput"
			label: qsTr("Edit bounds for")
			values: [
				{ label: qsTr("Capability indices"), value: "index" },
				{ label: qsTr("PPM"), value: "ppm" }
			]
			enabled: !independentCriteria.checked
			info: qsTr("Choose which bounds to edit. The other column uses the equivalent Cpk and PPM cutoffs for a centered normal process, even if a different distribution is fitted. Calculated index bounds are rounded to three decimal places. Calculated PPM bounds use up to four decimal places, with extra precision below 0.0001 PPM. Linked cutoffs require a nonnegative index and a positive PPM. The reported PPM is estimated from the fitted process.")
			onInitializedChanged: Qt.callLater(processCriteria.initializeCriteria)
			onActivated: Qt.callLater(processCriteria.boundaryEdited, processCriteria.editPpm)
		}

		ComponentsList
		{
			name: "processCriteria"
			id: processCriteria
			preferredWidth: Math.min(implicitWidth, Math.max(0, capabilityForm.availableWidth))

			addBorder: false

			// Rows get their own key: the right bound and label must come from their controls,
			// with "rightBound" or "classification" as the key the row key would replace the control values.
			optionKey: "region"

			addItemManually: true
			minimumItems: 2
			// JASP restores the cached controls of a deleted row when a new row gets the same key,
			// so every added row gets a fresh key
			newItemValue: "region" + Date.now()

			defaultValues:
			[
				{ classification: qsTr("Incapable"),    rightBound: 1.00, ppmBound: 2700 },
				{ classification: qsTr("Capable"),      rightBound: 1.33, ppmBound: 66 },
				{ classification: qsTr("Satisfactory"), rightBound: 1.50, ppmBound: 6.795 },
				{ classification: qsTr("Excellent"),    rightBound: 2.00, ppmBound: 0.002 },
				{ classification: qsTr("Super"),        rightBound: Infinity, ppmBound: 0 }
			]

			headerLabels:
			[
				{
					leftBound: qsTr("Lower"),
					classification: qsTr("Classification"),
					rightBound: qsTr("Upper"),
					ppmBound: qsTr("PPM lower")
				}
			]

			// Only the right bounds define the regions: each left bound shows the right bound of the row
			// above, the first left bound and the last right bound are open-ended. When a row is deleted
			// JASP neither updates rowIndex nor destroys that row's controls, and a deleted row whose
			// controls still change writes a stray entry into the option. So positions are looked up in
			// the list, and values are only written explicitly to the rows that are still in the list.
			property int rowRevision: 0
			property int thresholdRevision: 0
			property bool criteriaInitialized: false
			readonly property bool editPpm: criteriaBoundInput.currentValue === "ppm"
			readonly property int ppmDecimals: 9

			function safeRowAt(index)
			{
				if (index < 0 || index >= count)
					return null

				try			{ return rowAt(index) }
				catch (e)	{ return null }
			}

			function rowIndexOf(row)
			{
				for (var i = 0; i < count; ++i)
				{
					if (safeRowAt(i) === row)
						return i
				}

				return -1
			}

			function initializeCriteria()
			{
				if (criteriaInitialized || !initialized || !independentCriteria.initialized ||
					!criteriaBoundInput.initialized || count < 2)
					return
				for (let i = 0; i < count; ++i)
				{
					const row = safeRowAt(i)
					if (!row || !row.upperField.initialized || !row.ppmField.initialized)
						return
				}
				criteriaInitialized = true
				// Saved analyses with independent pairs retain their cutoffs.
				for (let i = 0; !independentCriteria.checked && i < count - 1; ++i)
				{
					const row = safeRowAt(i)
					if (!boundsCorrespond(Number(row.upperValue), Number(row.ppmValue), true))
						independentCriteria.checked = true
				}
				normalizeBoundaries()
			}

			function roundPpm(value)
			{
				return Number(value.toFixed(value < 0.0001 ? ppmDecimals : 4))
			}

			function pairedBound(value, fromPpm)
			{
				const preset = defaultValues.find(bound => (fromPpm ? bound.ppmBound : bound.rightBound) === value)
				if (preset)
					return fromPpm ? preset.rightBound : preset.ppmBound
				return fromPpm ? Number(CriteriaConversion.indexFromPpm(value).toFixed(3))
					: roundPpm(CriteriaConversion.ppmFromIndex(value))
			}

			function boundsCorrespond(index, ppm, saved = false)
			{
				if (!(index >= 0 && ppm > 0 && ppm <= 1e6))
					return false
				if (pairedBound(index, false) === ppm || pairedBound(ppm, true) === index)
					return true
				// Earlier linked cutoffs were saved with nine decimal places.
				return saved && (Number(CriteriaConversion.ppmFromIndex(index).toFixed(9)) === ppm ||
					Number(CriteriaConversion.indexFromPpm(ppm).toFixed(9)) === index)
			}

			function overviewThresholdValues()
			{
				var thresholds = []
				var ppm = overviewMetric.currentValue === "PPM"

				for (var i = 0; i < count - 1; ++i)
				{
					var row = safeRowAt(i)
					if (row && isFinite(Number(row.upperValue)))
						thresholds.push({ label: String(ppm ? row.ppmValue : row.upperValue), value: String(row.upperValue) })
				}
				return thresholds
			}

			// The dropdown keeps its value when that is still one of the boundaries. While the form loads it is
			// empty until the rows exist, and then restores the saved value itself. So only step in when the
			// selected boundary was edited or removed, and keep the selected position in that case.
			function refreshThresholds(keepPosition = false)
			{
				var oldIndex = statisticsProcessOverviewThreshold.currentIndex
				var oldValue = statisticsProcessOverviewThreshold.currentValue

				thresholdRevision++

				Qt.callLater(function() {
					// the form can be destroyed before the deferred call runs
					if (!processCriteria || !statisticsProcessOverviewThreshold)
						return

					var newValues = processCriteria.overviewThresholdValues().map(function(threshold) { return threshold.value })

					if (oldIndex >= 0 && newValues.length > 0 && (keepPosition || newValues.indexOf(oldValue) === -1))
						statisticsProcessOverviewThreshold.currentIndex = Math.min(oldIndex, newValues.length - 1)
				})
			}

			// A row that used to be last needs a finite cutoff when another row is added.
			function normalizeBoundaries()
			{
				rowRevision++
				for (let i = 0; i < count; ++i)
				{
					const row = safeRowAt(i)
					if (!row)
						continue

					if (i === count - 1)
					{
						if (isFinite(Number(row.upperValue)))
							row.upperValue = Infinity
						if (Number(row.ppmValue) !== 0)
							row.ppmValue = 0
					}
					else if (!isFinite(Number(row.upperValue)))
					{
						const previous = safeRowAt(i - 1)
						let ppm = previous ? roundPpm(Number(previous.ppmValue) / 10) : 2700
						if (!independentCriteria.checked)
							ppm = Math.max(ppm, 10 ** -ppmDecimals)
						row.ppmValue = ppm
						row.upperValue = independentCriteria.checked
							? (previous ? Number(previous.upperValue) + 1 : 1)
							: pairedBound(ppm, true)
					}
				}

				synchronizeLeftBounds()
				refreshThresholds()
				validateCriteria()
			}

			function synchronizeLeftBounds()
			{
				for (var i = 1; i < count; ++i)
				{
					var row = safeRowAt(i), previous = safeRowAt(i - 1)

					if (row && previous && Number(row.lowerValue) !== Number(previous.upperValue))
						row.lowerValue = previous.upperValue
				}
			}

			function boundaryEdited(fromPpm)
			{
				if (fromPpm && independentCriteria.checked)
				{
					refreshThresholds(true)
					validateCriteria()
					return
				}
				const values = []
				for (let i = 0; i < count - 1; ++i)
				{
					const row = safeRowAt(i)
					if (row)
						values.push({ index: Number(row.upperValue), ppm: Number(row.ppmValue) })
				}
				values.sort((a, b) => fromPpm ? b.ppm - a.ppm : a.index - b.index)

				for (let i = 0; i < values.length; ++i)
				{
					const row = safeRowAt(i)
					let { index, ppm } = values[i]
					if (!independentCriteria.checked && !boundsCorrespond(index, ppm))
					{
						if (fromPpm && ppm > 0 && ppm <= 1e6)
							index = pairedBound(ppm, true)
						else if (!fromPpm && index >= 0)
							ppm = pairedBound(index, false)
					}
					if ((!fromPpm || !independentCriteria.checked) && Number(row.upperValue) !== index)
						row.upperValue = index
					if ((fromPpm || !independentCriteria.checked) && Number(row.ppmValue) !== ppm)
						row.ppmValue = ppm
				}

				synchronizeLeftBounds()
				refreshThresholds(true)
				validateCriteria()
			}

			// Equal boundaries and empty labels are rejected here; a control error prevents
			// the analysis from running until the criteria are valid again.
			function validateCriteria()
			{
				for (var i = 0; i < count; ++i)
				{
					var row = safeRowAt(i)

					if (!row)
						continue

					var boundaryError = ""
					var previous = safeRowAt(i - 1)
					var labelError = ""
					if (String(row.labelValue).trim() === "")
						labelError = qsTr("Each region needs a Classification.")

					var ppmError = ""
					if (i < count - 1)
					{
						const index = Number(row.upperValue), ppm = Number(row.ppmValue)
						if (!independentCriteria.checked && (index < 0 || !(ppm > 0)))
						{
							if (editPpm)
								ppmError = qsTr("Linked PPM bounds must be greater than zero.")
							else
								boundaryError = qsTr("A linked index bound must be nonnegative and convert to a positive PPM bound.")
						}
						else if (previous && (index <= Number(previous.upperValue) || ppm >= Number(previous.ppmValue)))
						{
							if (independentCriteria.checked ? index <= Number(previous.upperValue) : !editPpm)
								boundaryError = qsTr("Index bounds must increase and PPM bounds must decrease in classification order.")
							if (independentCriteria.checked ? ppm >= Number(previous.ppmValue) : editPpm)
								ppmError = qsTr("Index bounds must increase and PPM bounds must decrease in classification order.")
						}
					}

					row.showErrors(boundaryError, labelError, ppmError)
				}
			}

			onCountChanged:
			{
				newItemValue = "region" + Date.now()
				Qt.callLater(criteriaInitialized ? normalizeBoundaries : initializeCriteria)
			}
			onInitializedChanged: Qt.callLater(initializeCriteria)

			rowComponent: Row
			{
				id: criterionRow
				spacing: 6

				property alias lowerValue: lowerBound.value
				property alias upperValue: upperBound.value
				property alias ppmValue: ppmBound.value
				property alias labelValue: labelField.value
				property alias upperField: upperBound
				property alias ppmField: ppmBound

				property int position:
				{
					var revision = processCriteria.rowRevision
					return processCriteria.rowIndexOf(criterionRow)
				}
				property bool isFirstRow: position === 0
				property bool isLastRow:  position === processCriteria.count - 1

				function showErrors(boundaryError, labelError, ppmError)
				{
					if (boundaryError !== "")
						upperBound.addControlErrorPermanent(boundaryError)
					else
						upperBound.clearControlError()

					if (labelError !== "")
						labelField.addControlErrorPermanent(labelError)
					else
						labelField.clearControlError()

					if (ppmError !== "")
						ppmBound.addControlErrorPermanent(ppmError)
					else
						ppmBound.clearControlError()
				}

				// Left bound: shows the right bound of the row above (set by the list), hidden but kept
				// for the header alignment in the first row
				DoubleField
				{
					id: lowerBound
					name: "leftBound"
					defaultValue: -Infinity
					opacity: criterionRow.isFirstRow ? 0 : 1
					enabled: false
					info: qsTr("Lower index bound inherited from the preceding classification.")

					negativeValues: true
					decimals: 4
					fieldWidth: 80
				}

				Label
				{
					text: criterionRow.isFirstRow ? "" : "≤"
					width: 10
				}

				TextField
				{
					id: labelField
					name: "classification"
					startValue: qsTr("Region %1").arg(rowIndex + 1)
					fieldWidth: 120
					info: qsTr("Name of this process classification, shared by all metrics.")
					// deferred: the typed text is only stored in value after this handler
					onEditingFinished: Qt.callLater(processCriteria.validateCriteria)
				}

				Label
				{
					text: criterionRow.isLastRow ? "" : "<"
					width: 10
				}

				// Right bound, hidden for the last row
				DoubleField
				{
					id: upperBound
					name: "rightBound"

					opacity: criterionRow.isLastRow ? 0 : 1
					enabled: !criterionRow.isLastRow && (independentCriteria.checked || !processCriteria.editPpm)
					info: qsTr("Upper bound for the capability indices in this classification.")

					defaultValue: Infinity
					negativeValues: true
					decimals: 4
					fieldWidth: 90

					onEditingFinished: Qt.callLater(processCriteria.boundaryEdited, false)
					onInitializedChanged: Qt.callLater(processCriteria.initializeCriteria)
				}

				DoubleField
				{
					id: ppmBound
					name: "ppmBound"
					defaultValue: [2700, 66, 6.795, 0.002][rowIndex] || 0
					opacity: criterionRow.isLastRow ? 0 : 1
					enabled: !criterionRow.isLastRow && (independentCriteria.checked || processCriteria.editPpm)
					info: qsTr("Lower PPM bound for this classification. At the cutoff, the process is assigned to the better classification.")
					min: 0
					max: 1000000
					decimals: processCriteria.ppmDecimals
					fieldWidth: 120
					onEditingFinished: Qt.callLater(processCriteria.boundaryEdited, true)
					onInitializedChanged: Qt.callLater(processCriteria.initializeCriteria)
				}
			}
		}
	}

	Section
	{
		title:	qsTr("Statistics")


		Group
		{

			Group
			{
				columns: 2
				title: qsTr("Metrics")
				info: qsTr("Select the process capability metrics to report.")
				CheckBox { id: metricCp; name: "statisticsMetricsCp";   label: qsTr("Cp");  checked: false }
				CheckBox { id: metricCpu; name: "statisticsMetricsCpu";	 label: qsTr("Cpu"); checked: false }
				CheckBox { id: metricCpl; name: "statisticsMetricsCpl";	 label: qsTr("Cpl"); checked: false }
				CheckBox { id: metricCpk; name: "statisticsMetricsCpk";	 label: qsTr("Cpk"); checked: true }
				CheckBox { id: metricCpc; name: "statisticsMetricsCpc";	 label: qsTr("Cpc"); checked: false }
				CheckBox { id: metricCpm; name: "statisticsMetricsCpm";	 label: qsTr("Cpm"); checked: false }
				CheckBox
				{
					id: metricPPM
					name: "statisticsMetricsPPM"
					label: qsTr("PPM")
				info: qsTr("Expected number of measurements outside the specification limits per million. Lower values are better. Set the PPM classification cutoffs under Process Criteria.")
				}
			}

			CheckBox
			{
				name: "statisticsIntervalTable"
				label: qsTr("Interval table")
				info: qsTr("Show posterior probabilities for the process criteria defined above.")
			}

			CheckBox
			{
				name: "statisticsParameterEstimates"
				label: qsTr("Parameter estimates")
				enabled: advancedEstimationMethod.value === "mcmc" || priorPredictive.checked || posteriorPredictive.checked
				info: qsTr("Show parameter estimates, credible intervals, effective sample sizes, R-hat, and sampler diagnostics for MCMC, including additional predictive MCMC fits.")
			}

			CIField
			{
				name: "statisticsCredibleInterval"
				label: qsTr("Credible interval")
				info: qsTr("Width of the credible intervals in the Capability Table and Parameter estimates table.")
			}
		}

		CheckBox
		{
			name: "statisticsProcessOverview"
			id: statisticsProcessOverview
			label: qsTr("Process overview")
			info: qsTr("Show a four-panel overview of the process. The PPM overview reports the posterior probability of meeting or falling below the selected threshold.")

			DropDown
			{
				id: overviewMetric
				name: "statisticsProcessOverviewCapabilityMetric"
				label: qsTr("Capability metric")
				values:
				[
					{ label: "Cp",  value: "Cp"  },
					{ label: "Cpu", value: "Cpu" },
					{ label: "Cpl", value: "Cpl" },
					{ label: "Cpk", value: "Cpk" },
					{ label: "Cpc", value: "Cpc" },
					{ label: "Cpm", value: "Cpm" },
					{ label: qsTr("PPM"), value: "PPM" }
				]
				indexDefaultValue: 3
			}

			DropDown
			{
				name: "statisticsProcessOverviewThreshold"
				id: statisticsProcessOverviewThreshold
				label: qsTr("Threshold")
				indexDefaultValue: 1

				values:
				{
					var revision = processCriteria.thresholdRevision
					return processCriteria.overviewThresholdValues()
				}
			}

			DropDown
			{
				name: "statisticsProcessOverviewSensitivityAnalysisPrior"
				label: qsTr("Sensitivity analysis prior")
				info: qsTr("Prior used for the sensitivity analysis.")
				values: [
					{ label: qsTr("DCSI"),             value: "DCSI" },
					{ label: qsTr("Jeffreys"),         value: "Jeffreys" },
					{ label: qsTr("Unit information"), value: "unit_information" }
				]
				indexDefaultValue: 0
			}

			Common.SequentialUpdates
			{
				baseName: "statisticsProcessOverview"
			}
		}
	}


	Section
	{

		title: qsTr("Prior and Posterior Inference")

		Common.PlotLayout
		{
			id: priorAndPosteriorInferencePriorDistribution
			baseName: "priorAndPosteriorInferencePriorDistribution"
			baseLabel: qsTr("Prior distribution")
			hasPrior: false
		}

		Common.PlotLayout
		{
			id: priorAndPosteriorInferencePosteriorDistribution
		}

		Common.PlotPanelLayout
		{
			id: inferenceLayout
			allowCombined: !mixedPpm
			baseName: "priorAndPosteriorInference"
			enabled: priorAndPosteriorInferencePosteriorDistribution.checked || priorAndPosteriorInferencePriorDistribution.checked
		}

		Common.PlotAxes
		{
			baseName: "priorAndPosteriorInference"
			enabled: priorAndPosteriorInferencePosteriorDistribution.checked || priorAndPosteriorInferencePriorDistribution.checked
			allowCustom: !mixedPpm
			positiveX: metricPPM.checked
			multiplePanels: !mixedPpm && selectedMetricCount > 1 && inferenceLayout.value === "multiplePanels"
		}

		Group
		{
			CheckBox
			{
				enabled:	priorAndPosteriorInferencePosteriorDistribution.checked || priorAndPosteriorInferencePriorDistribution.checked
				name:		"priorAndPosteriorInferenceShowProcessCriteria"
				label:		qsTr("Show process criteria")
				checked:	true
				info:		qsTr("Shade the density by process classification. Colors have the same meaning for every metric.")
			}
		}

	}

	Section
	{
		title: qsTr("Sequential Analysis")

		Common.PlotLayout
		{
			id: sequentialAnalysisPointEstimatePlot
			baseName: "sequentialAnalysisPointEstimatePlot"
			baseLabel: qsTr("Point estimate plot")
			hasPrior: false
			hasMode: false
			pointEstimateChecked: true
		}

		Common.PlotLayout
		{
			id: sequentialAnalysisIntervalEstimatePlot
			baseName: "sequentialAnalysisIntervalEstimatePlot"
			baseLabel: qsTr("Interval estimate plot")
			plotInfo: qsTr("At each cumulative update, show the posterior probability that each selected capability metric lies between its specified bounds. Capability indices share an interval, and PPM uses its own interval in parts per million. The horizontal axis shows the number of observations included.")
			hasPrior: false
			hasEstimate: false
			hasCi: false
			hasInterval: true
			showIntervalBounds: selectedMetricCount > (metricPPM.checked ? 1 : 0)
			showPpmIntervalBounds: metricPPM.checked
		}

		Common.SequentialUpdates
		{
			baseName: "sequentialAnalysis"
			enabled: sequentialAnalysisPointEstimatePlot.checked || sequentialAnalysisIntervalEstimatePlot.checked
		}

		Common.PlotPanelLayout
		{
			id: sequentialLayout
			allowCombined: !mixedPpm
			baseName: "sequentialAnalysis"
			enabled: sequentialAnalysisPointEstimatePlot.checked || sequentialAnalysisIntervalEstimatePlot.checked
		}

		Common.PlotAxes
		{
			baseName: "sequentialAnalysis"
			allowNegativeY: true
			enabled: sequentialAnalysisPointEstimatePlot.checked || sequentialAnalysisIntervalEstimatePlot.checked
			allowCustom: !mixedPpm && !(metricPPM.checked && sequentialAnalysisIntervalEstimatePlot.checked && sequentialAnalysisPointEstimatePlot.checked)
			positiveY: metricPPM.checked && sequentialAnalysisPointEstimatePlot.checked
			multiplePanels: !mixedPpm && selectedMetricCount > 1 && sequentialLayout.value === "multiplePanels"
		}

		Group
		{
			CheckBox
			{
					enabled:	sequentialAnalysisPointEstimatePlot.checked
				id:			sequentialAnalysisAdditionalInfo
				name:		"sequentialAnalysisShowProcessCriteria"
				label:		qsTr("Show process criteria")
				checked:	true
				info:		qsTr("Label the secondary right axis of the Point estimate plot with the Process Criteria classifications and boundaries.")
			}

		}
	}

	Section
	{

		title: qsTr("Prior and Posterior Predictive Plots")

		Common.PlotLayout
		{
			baseName: "priorAndPosteriorPredictivePlotsPriorPredictiveDistribution"
			id: priorPredictive
			baseLabel: qsTr("Prior predictive distribution")
			hasPrior: false
			plotInfo: qsTr("Show the distribution of future measurements implied by the prior and the observation model. Set the number of draws under Advanced when using numerical integration.")
		}

		Common.PlotLayout
		{
			baseName: "priorAndPosteriorPredictivePlotsPosteriorPredictiveDistribution"
			id: posteriorPredictive
			baseLabel: qsTr("Posterior predictive distribution")
			hasPrior: false
			plotInfo: qsTr("Show the distribution of future measurements given the observed data. Set the number of draws under Advanced when the integration fit can generate the draws directly.")
		}
	}


	Section
	{
		title: qsTr("Prior Distributions (Custom)")
		columns: 1
		enabled: priorDistribution.currentValue === "custom"
		onEnabledChanged: expanded = enabled

		DropDown
		{
			name: "priorDistributionsCustomSpecification"
			id: priorDistributionsCustomSpecification
			label: qsTr("Specification")
			values: [
				{ label: qsTr("Independent"), value: "independent" },
				{ label: qsTr("Dependent"), value: "dependent" }
			]
			info: qsTr("Independent priors specify a separate distribution for each parameter. The dependent Normal–Inverse-Gamma prior specifies the mean conditional on the process variance. For Student-t data, the dependent prior uses the default prior for the degrees of freedom.")
		}

		Common.Priors
		{
			id: independentPriors
			visible: priorDistributionsCustomSpecification.currentValue === "independent"
			width1: Math.max(70 * preferencesModel.uiScale, dependentMeanLabel.implicitWidth)
			priorType: dataDistribution.currentValue === "normal" ? "normalModel" : "tModel"
			hasTruncation: true
		}

		ColumnLayout
		{
			id: dependentPriors
			visible: priorDistributionsCustomSpecification.currentValue === "dependent"
			Layout.fillWidth: true
			spacing: 0
			property real parameterWidth: independentPriors.width1 + 12 * preferencesModel.uiScale

			RowLayout
			{
				Layout.fillWidth: true
				Layout.leftMargin: jaspTheme.contentMargin
				Layout.rightMargin: jaspTheme.contentMargin
				Label { text: qsTr("Parameter"); Layout.preferredWidth: dependentPriors.parameterWidth; Layout.minimumWidth: dependentPriors.parameterWidth }
				Label { text: qsTr("Distribution"); Layout.preferredWidth: independentPriors.width2 }
				Label { text: qsTr("Parameters"); Layout.preferredWidth: independentPriors.width3; Layout.fillWidth: true }
			}

			Rectangle
			{
				Layout.fillWidth: true
				implicitHeight: dependentPriorRows.implicitHeight + 2 * jaspTheme.contentMargin
				implicitWidth: dependentPriorRows.implicitWidth + 2 * jaspTheme.contentMargin
				color: jaspTheme.analysisBackgroundColor
				border.color: jaspTheme.borderColor
				radius: jaspTheme.borderRadius

				GridLayout
				{
					id: dependentPriorRows
					anchors.fill: parent
					anchors.margins: jaspTheme.contentMargin
					columns: 3
					rowSpacing: 1
					columnSpacing: 5

					Label
					{
						id: dependentMeanLabel
						text: qsTr("Mean | Sigma")
						Layout.preferredWidth: dependentPriors.parameterWidth
						Layout.minimumWidth: dependentPriors.parameterWidth
					}
					Label { text: qsTr("Normal(μ,σ/√κ)"); Layout.preferredWidth: independentPriors.width2 }
					Row
					{
						Layout.preferredWidth: independentPriors.width3
						Layout.fillWidth: true
						spacing: 4 * preferencesModel.uiScale
						DoubleField
						{
							name: "priorDistributionsCustomDependentMeanMu"
							label: "μ"
							defaultValue: 0
							negativeValues: true
							fieldWidth: 40 * preferencesModel.uiScale
							useExternalBorder: false
							showBorder: true
							info: qsTr("The conditional mean prior is Normal with location μ and variance σ² / κ. Its variance increases with the process variance.")
						}
						DoubleField
						{
							name: "priorDistributionsCustomDependentMeanKappa"
							label: "κ"
							defaultValue: 1
							min: 0
							inclusive: JASP.None
							fieldWidth: 40 * preferencesModel.uiScale
							useExternalBorder: false
							showBorder: true
						}
					}

					Label { text: qsTr("Sigma²"); Layout.preferredWidth: dependentPriors.parameterWidth; Layout.minimumWidth: dependentPriors.parameterWidth }
					Label { text: qsTr("Inverse-Gamma(α,β)"); Layout.preferredWidth: independentPriors.width2 }
					Row
					{
						Layout.preferredWidth: independentPriors.width3
						Layout.fillWidth: true
						spacing: 4 * preferencesModel.uiScale
						DoubleField
						{
							name: "priorDistributionsCustomDependentSigmaSquaredAlpha"
							label: "α"
							defaultValue: 1
							min: 0
							inclusive: JASP.None
							fieldWidth: 40 * preferencesModel.uiScale
							useExternalBorder: false
							showBorder: true
							info: qsTr("σ² ~ Inverse-Gamma(α, β), with density proportional to (σ²)^(−α−1) exp(−β/σ²).")
						}
						DoubleField
						{
							name: "priorDistributionsCustomDependentSigmaSquaredBeta"
							label: "β"
							defaultValue: 0.15
							min: 0
							inclusive: JASP.None
							fieldWidth: 40 * preferencesModel.uiScale
							useExternalBorder: false
							showBorder: true
						}
					}
				}
			}
		}
	}

	Section
	{
		title: qsTr("Advanced")

		Group
		{
			RadioButtonGroup
			{
				name: "advancedEstimationMethod"
				id: advancedEstimationMethod
				title: qsTr("Estimation method")
				info: qsTr("Method used to estimate the posterior distribution. Numerical integration is available for the normal distribution; Student-t requires MCMC.")

				RadioButton
				{
					value: "integration"
					label: qsTr("Numerical integration")
					checked: dataDistribution.currentValue === "normal"
					enabled: dataDistribution.currentValue === "normal"
				}

				RadioButton
				{
					value: "mcmc"
					label: qsTr("MCMC")
					checked: dataDistribution.currentValue === "studentT"
				}
			}

			Group
			{
				title: qsTr("MCMC Settings")
				enabled: advancedEstimationMethod.value === "mcmc" || priorPredictive.checked || posteriorPredictive.checked
				info: qsTr("Adjust MCMC settings for estimation and for predictive sampling when numerical integration requires an additional MCMC fit.")
				IntegerField
				{
					name: "advancedMcmcSettingsIterations"
					id: samplingIterations
					label: qsTr("Iterations")
					defaultValue: 5000
					min: 100
					max: 100000000
					info: qsTr("Number of sampling iterations per chain after warmup and before thinning. Warmup iterations are added to this number.")
				}
				IntegerField
				{
					name: "advancedMcmcSettingsWarmup"
					label: qsTr("Warmup")
					defaultValue: 1000
					min: 100
					max: 100000000
					info: qsTr("Number of warmup iterations per chain, performed before the sampling iterations.")
				}
				IntegerField
				{
					name: "advancedMcmcSettingsChains"
					label: qsTr("Chains")
					defaultValue: 1
					min: 1
					max: 128
					info: qsTr("Number of MCMC chains to run.")
				}
				IntegerField
				{
					name: "advancedMcmcSettingsThin"
					label: qsTr("Thin")
					defaultValue: 1
					min: 1
					max: Math.floor(samplingIterations.value / 10)
					info: qsTr("Keep every nth MCMC sample. Thinning is limited to one tenth of the sampling iterations.")
				}
				DoubleField
				{
					name: "advancedMcmcSettingsAdaptDelta"
					label: qsTr("Adapt delta")
					defaultValue: 0.80
					min: 0
					max: 1
					inclusive: JASP.None
					decimals: 4
					info: qsTr("Target acceptance probability for the MCMC sampler.")
				}
				IntegerField
				{
					name: "advancedMcmcSettingsMaximumTreedepth"
					label: qsTr("Maximum treedepth")
					defaultValue: 15
					min: 1
					max: 100
					info: qsTr("Maximum tree depth used by the MCMC sampler.")
				}
			}
		}

		SetSeed { }

		IntegerField
		{
			name: "advancedPriorSamples"
			label: qsTr("Prior samples")
			fieldWidth: 1.5 * jaspTheme.numericFieldWidth
			defaultValue: 200000
			min: 1000
			max: 100000000
			enabled: advancedEstimationMethod.value === "integration"
			info: qsTr("Number of Monte Carlo draws for prior-only summaries that require simulation with numerical integration.")
		}

		IntegerField
		{
			name: "advancedPriorPredictiveSamples"
			label: qsTr("Prior predictive samples")
			fieldWidth: 1.5 * jaspTheme.numericFieldWidth
			defaultValue: 10000
			min: 100
			max: 1000000
			enabled: advancedEstimationMethod.value === "integration" && priorPredictive.checked
			info: qsTr("Number of simulated future measurements for the prior predictive plot when the numerical integration fit supports predictive sampling. If MCMC is used, including as a fallback, the plot uses one future measurement per retained draw.")
		}

		IntegerField
		{
			name: "advancedPosteriorPredictiveSamples"
			label: qsTr("Posterior predictive samples")
			fieldWidth: 1.5 * jaspTheme.numericFieldWidth
			defaultValue: 10000
			min: 100
			max: 1000000
			enabled: advancedEstimationMethod.value === "integration" && posteriorPredictive.checked
			info: qsTr("Number of simulated future measurements for the posterior predictive plot when the numerical integration fit supports predictive sampling. If MCMC is used, including as a fallback, the plot uses one future measurement per retained draw.")
		}

		CheckBox
		{
			id: independentCriteria
			name: "advancedIndependentProcessCriteria"
			label: qsTr("Set index and PPM bounds separately")
			info: qsTr("Edit both Process Criteria columns independently. When this option is cleared, the column selected under Process Criteria supplies the bounds and the other column is recalculated.")
			onInitializedChanged: Qt.callLater(processCriteria.initializeCriteria)
			onCheckedChanged:
			{
				if (processCriteria.criteriaInitialized)
				{
					if (checked)
						Qt.callLater(processCriteria.validateCriteria)
					else
						Qt.callLater(processCriteria.boundaryEdited, processCriteria.editPpm)
				}
			}
		}
	}
}
