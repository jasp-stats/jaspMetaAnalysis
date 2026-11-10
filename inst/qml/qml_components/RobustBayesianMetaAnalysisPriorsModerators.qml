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
// You should have received a copy of the GNU Affero General Public License
// along with this program.  If not, see <http://www.gnu.org/licenses/>.
//
import QtQuick
import QtQuick.Layouts
import JASP.Controls
import JASP

// Prior distributions for all meta-regression terms (continuous, factor, and interaction terms);
// terms containing a factor offer the factor prior distributions.
// RoBMA codes a factor by one contrast in all its terms and in both hypotheses: the contrast is set at the factor's
// main effect in the alternative prior distributions, and the interactions and the null prior distributions follow it.
ColumnLayout
{
	id:								moderatorPriors
	spacing: 						0
	property string componentType:	"Default type"
	property var	predictorsList:	null
	property var	alternativeList: null	// the alternative prior distributions list (sets the contrasts of the null prior distributions)
	property alias	priorsList:		priorsListItem
	readonly property var contrastList:	componentType === "null" ? alternativeList : priorsListItem

	// JASP joins the variables of an interaction term with " * " (Windows) or " ﹡ " (other platforms)
	function termVariables(value)
	{
		return String(value).split(/ \* | ﹡ /)
	}

	function isFactorVariable(variable)
	{
		if (predictorsList === null)
			return false
		var type = predictorsList.getVariableType(variable)
		return type === columnTypeNominal || type === columnTypeOrdinal
	}

	// interaction terms have no single type, they contain a factor if any of their variables is a factor
	function interactionHasFactor(value)
	{
		return termVariables(value).some(isFactorVariable)
	}

	// the contrast of a term from the contrasts set at the main effects of its factors; the count argument re-evaluates the binding once the main effect rows exist
	function factorContrast(value, count)
	{
		var contrasts = []
		var variables = termVariables(value)
		for (var i = 0; i < variables.length; i++)
		{
			var control = isFactorVariable(variables[i]) && contrastList ? contrastList.getRowControl(variables[i], "contrast") : null
			if (control)
				contrasts.push(control.currentValue)
		}
		return combinedContrast(contrasts)
	}

	// factor x factor interaction columns are the products of the factors' main-effect codings: with a (spherical) mean-difference
	// or orthonormal coded factor, the interaction prior needs to be spherical too (as .robmaTermContrast in R)
	function combinedContrast(contrasts)
	{
		if (contrasts.length === 0 || contrasts.indexOf("meandif") >= 0)
			return "meandif"
		if (contrasts.indexOf("orthonormal") >= 0)
			return "orthonormal"
		if (contrasts.indexOf("treatment") >= 0)
			return "treatment"
		return "independent"
	}

	Label
	{
		text: componentType === "null" ? qsTr("Moderators (null)") : qsTr("Moderators")
	}

	Item
	{
		implicitWidth:	parent.width
		implicitHeight: priorLabel.implicitHeight
		Label { text: qsTr("Prior");		anchors.right: parent.right; id: priorLabel	}
		Label { text: qsTr("Truncation");	anchors.right: parent.right; anchors.rightMargin: 125 * preferencesModel.uiScale - implicitWidth }
	}
	Item
	{
		implicitWidth:	parent.width
		implicitHeight: priorLabel.implicitHeight
		Label { text: qsTr("weights");			anchors.right: parent.right; 	}
		Label { text: qsTr("Upper");			anchors.right: parent.right; anchors.rightMargin: 85 * preferencesModel.uiScale - implicitWidth}
		Label { text: qsTr("Lower");			anchors.right: parent.right; anchors.rightMargin: 125 * preferencesModel.uiScale - implicitWidth}
		Label { text: qsTr("Parameters");		anchors.right: parent.right; anchors.rightMargin: 285 * preferencesModel.uiScale - implicitWidth}
		Label { text: qsTr("Distribution");		anchors.right: parent.right; anchors.rightMargin: 385 * preferencesModel.uiScale - implicitWidth}
		Label { text: qsTr("Contrast");			anchors.right: parent.right; anchors.rightMargin: 480 * preferencesModel.uiScale - implicitWidth; visible: componentType !== "null" }
	}

	VariablesList
	{
		id				: priorsListItem
		name			: componentType === "null" ? "priorsModeratorsNull" : "priorsModerators"
		source			: "effectSizeModelTerms"
		listViewType	: JASP.AssignedVariables
		draggable		: false
		optionKey		: "value"
		preferredHeight : 150 * preferencesModel.uiScale

		rowComponent: RowLayout
		{
			// factor terms and interactions with a factor use the factor prior distributions
			property bool isFactor:	rowType === "nominal" || rowType === "ordinal" || (rowType === "unknown" && moderatorPriors.interactionHasFactor(rowValue))
			// only the main effects of the alternative prior distributions set the contrast
			property bool setsContrast: componentType !== "null" && rowType !== "unknown"
			property string termContrast: setsContrast ? contrastItem.currentValue : moderatorPriors.factorContrast(rowValue, moderatorPriors.contrastList ? moderatorPriors.contrastList.count : 0)
			property bool isFactorPrior: typeItem.currentValue === "mnormal" || typeItem.currentValue === "mt" || typeItem.currentValue === "spike0"
			property bool hasTruncation: typeItem.currentValue !== "spike" && typeItem.currentValue !== "uniform" && typeItem.currentValue !== "none" && !isFactorPrior

			spacing:				6 * preferencesModel.uiScale
			layoutDirection:		Qt.RightToLeft

			FormulaField
			{
				name: 				"priorWeight"
				value:				"1"
				min: 				0
				inclusive: 			JASP.None
				fieldWidth:			35 * preferencesModel.uiScale
				useExternalBorder:	false
				showBorder:			true
			}

			Row
			{
				spacing:				2 * preferencesModel.uiScale
				Layout.preferredWidth:	85 * preferencesModel.uiScale

				FormulaField
				{
					id:					truncationLower
					name: 				"truncationLower"
					visible:			hasTruncation
					value:				(typeItem.currentValue === "gammaK0" || typeItem.currentValue === "gammaAB" || typeItem.currentValue === "invgamma" ||
										typeItem.currentValue === "lognormal" || typeItem.currentValue === "beta") ? "0" : "-Inf"
					min:				(typeItem.currentValue === "gammaK0" || typeItem.currentValue === "gammaAB" || typeItem.currentValue === "invgamma" ||
										typeItem.currentValue === "lognormal" || typeItem.currentValue === "beta") ? "0" : "-Inf"
					max: 				truncationUpper.value
					inclusive: 			JASP.MinOnly
					fieldWidth:			40 * preferencesModel.uiScale
					useExternalBorder:	false
					showBorder:			true
				}
				FormulaField
				{
					id:					truncationUpper
					name: 				"truncationUpper"
					visible:			hasTruncation
					value:				(typeItem.currentValue === "beta") ? "1" : "Inf"
					max:				(typeItem.currentValue === "beta") ? "1" : "Inf"
					min: 				truncationLower ? truncationLower.value : 0
					inclusive: 			JASP.MaxOnly
					fieldWidth:			40 * preferencesModel.uiScale
					useExternalBorder:	false
					showBorder:			true
				}
			}

			Row
			{
				spacing:				2 * preferencesModel.uiScale
				Layout.preferredWidth:	150 * preferencesModel.uiScale

				FormulaField
				{
					label:				"μ"
					name:				"mu"
					visible:			typeItem.currentValue === "normal"		||
										typeItem.currentValue === "lognormal"	||
										typeItem.currentValue === "t"
					value:				"0"
					inclusive:			JASP.None
					fieldWidth: 		40 * preferencesModel.uiScale
					useExternalBorder:	false
					showBorder: 		true
				}
				FormulaField
				{
					label:				"x₀"
					name:				"x0"
					visible:			typeItem.currentValue === "cauchy"	||
										typeItem.currentValue === "spike"
					value:				"0"
					inclusive:			JASP.None
					fieldWidth: 		40 * preferencesModel.uiScale
					useExternalBorder:	false
					showBorder: 		true
				}
				FormulaField
				{
					label:				"σ"
					name:				"sigma"
					visible:			typeItem.currentValue === "normal"		||
										typeItem.currentValue === "lognormal"	||
										typeItem.currentValue === "t"			||
										typeItem.currentValue === "mnormal"		||
										typeItem.currentValue === "mt"
					value:				"0.25"
					min:				0
					inclusive:			JASP.None
					fieldWidth: 		40 * preferencesModel.uiScale
					useExternalBorder:	false
					showBorder: 		true
				}
				FormulaField
				{
					label:				"k"
					name:				"k"
					visible:			typeItem.currentValue === "gammaK0"
					value:				"1"
					min:				0
					inclusive:			JASP.None
					fieldWidth: 		40 * preferencesModel.uiScale
					useExternalBorder:	false
				}
				FormulaField
				{
					label:				"θ"
					name:				"theta"
					visible:			typeItem.currentValue === "cauchy"	||
										typeItem.currentValue === "gammaK0"
					value:				"1"
					min:				0
					inclusive:			JASP.None
					fieldWidth: 		40 * preferencesModel.uiScale
					useExternalBorder:	false
					showBorder: 		true
				}
				FormulaField
				{
					label:				"ν"
					name:				"nu"
					visible:			typeItem.currentValue === "t" ||
										typeItem.currentValue === "mt"
					value:				"2"
					min:				1
					inclusive:			JASP.MinOnly
					fieldWidth: 		40 * preferencesModel.uiScale
					useExternalBorder:	false
					showBorder: 		true
				}
				FormulaField
				{
					label:				"α"
					name:				"alpha"
					visible:			typeItem.currentValue === "gammaAB"	 ||
										typeItem.currentValue === "invgamma" ||
										typeItem.currentValue === "beta"
					value:				"1"
					min:				0
					inclusive:			JASP.None
					fieldWidth: 		40 * preferencesModel.uiScale
					useExternalBorder:	false
					showBorder: 		true
				}
				FormulaField
				{
					label:				"β"
					name:				"beta"
					visible:			typeItem.currentValue === "gammaAB"	 ||
										typeItem.currentValue === "invgamma" ||
										typeItem.currentValue === "beta"
					value:				"0.15"
					min:				0
					inclusive:			JASP.None
					fieldWidth: 		40 * preferencesModel.uiScale
					useExternalBorder:	false
					showBorder: 		true
				}
				FormulaField
				{
					label:				"a"
					name:				"a"
					id:					a
					visible:			typeItem.currentValue === "uniform"
					value:				"0"
					max:				b.value
					inclusive:			JASP.None
					fieldWidth: 		40 * preferencesModel.uiScale
					useExternalBorder:	false
					showBorder: 		true
				}
				FormulaField
				{
					label:				"b"
					name:				"b"
					id:					b
					visible:			typeItem.currentValue === "uniform"
					value:				"1"
					min:				a.value
					inclusive:			JASP.None
					fieldWidth: 		40 * preferencesModel.uiScale
					useExternalBorder:	false
					showBorder: 		true
				}
			}

			DropDown
			{
				id:					typeItem
				name:				"type"
				fieldWidth:			95 * preferencesModel.uiScale
				useExternalBorder:	true
				startValue:
					if (!isFactor)
						componentType === "null" ? "spike" : "normal"
					else if (termContrast === "meandif" || termContrast === "orthonormal")
						componentType === "null" ? "spike0" : "mnormal"
					else
						componentType === "null" ? "spike" : "normal"
				values:
					if (isFactor && (termContrast === "meandif" || termContrast === "orthonormal"))
				[
					{ label: qsTr("M-Normal(μ=0,σ)"),		value: "mnormal"},
					{ label: qsTr("M-T(μ=0,σ,v)"),			value: "mt"},
					{ label: qsTr("Spike(x₀=0)"),			value: "spike0"},
					{ label: qsTr("None"),					value: "none"}
				]
					else
				[
					{ label: qsTr("Normal(μ,σ)"),			value: "normal"},
					{ label: qsTr("Student-t(μ,σ,v)"),		value: "t"},
					{ label: qsTr("Cauchy(x₀,θ)"),			value: "cauchy"},
					{ label: qsTr("Gamma(α,β)"),			value: "gammaAB"},
					{ label: qsTr("Gamma(k,θ)"),			value: "gammaK0"},
					{ label: qsTr("Inverse-Gamma(α,β)"),	value: "invgamma"},
					{ label: qsTr("Log-Normal(μ,σ)"),		value: "lognormal"},
					{ label: qsTr("Beta(α,β)"),				value: "beta"},
					{ label: qsTr("Uniform(a,b)"),			value: "uniform"},
					{ label: qsTr("Spike(x₀)"),				value: "spike"},
					{ label: qsTr("None"),					value: "none"}
				]
			}

			DropDown
			{
				id:					contrastItem
				name:				"contrast"
				visible:			isFactor && setsContrast
				fieldWidth:			90 * preferencesModel.uiScale
				useExternalBorder:	true
				startValue:			"meandif"
				values:
				[
					{ label: qsTr("Mean dif."),				value: "meandif"},
					{ label: qsTr("Treatment"),				value: "treatment"},
					{ label: qsTr("Orthonormal"),			value: "orthonormal"},
					{ label: qsTr("Independent"),			value: "independent"}
				]
			}
		}
	}
}
