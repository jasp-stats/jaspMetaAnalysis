import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("Effectiveness of the BCG Vaccine Against Tuberculosis")
		description:	qsTr("Results from 13 studies examining the effectiveness of the Bacillus Calmette-Guerin (BCG) vaccine against tuberculosis. <br><br> The example JASP file demonstrates a effect size calculation from the summary statistics, a funnel plot analysis for visual exploration of the results, and a meta-regression analysis with forest plot and bubble plot visualizations.<br><br> <i> Data set retrieved from the R package metadat.</i>")
		path:			"examples/Effectiveness of the BCG Vaccine Against Tuberculosis.jasp"
		dataFile:		"examples/Effectiveness of the BCG Vaccine Against Tuberculosis.csv"
	}

	DataFile
	{
		name:			qsTr("Effects of Modified School Calendars on Student Achievement")
		description:	qsTr("Results from 56 studies on the effects of modified school calendars on student achievement. <br><br> The example JASP file demonstrates a multilevel meta-analysis. <br><br> <i> Data set retrieved from the R package metadat.</i>")
		path:			"examples/Effects of Modified School Calendars on Student Achievement.jasp"
		dataFile:		"examples/Effects of Modified School Calendars on Student Achievement.csv"
	}

	DataFile
	{
		name:			qsTr("Temporal Trends in Fish Community Structures in French Rivers")
		description:	qsTr("Results from studies examining changes in the abundance of fish species in French rivers. <br><br> The example JASP file demonstrates a multilevel and spatial meta-analysis. <br><br> <i> Data set retrieved from the R package metadat.</i>")
		path:			"examples/Temporal Trends in Fish Community Structures in French Rivers.jasp"
		dataFile:		"examples/Temporal Trends in Fish Community Structures in French Rivers.csv"
	}

	DataFile
	{
		name:			qsTr("Recidivism and Mental Health in Delinquent Juveniles")
		description:	qsTr("Results from studies examining the comparing recidivism rates among delinquent juveniles with vs. without a mental health disorder. <br><br> The example JASP file demonstrates a multilevel multivariate meta-analysis with complex dependencies between effect size estimates. <br><br> <i> Data set retrieved from the R package metadat.</i>")
		path:			"examples/Recidivism and Mental Health in Delinquent Juveniles.jasp"
		dataFile:		"examples/Recidivism and Mental Health in Delinquent Juveniles.csv"
	}

	DataFile
	{
		name:			qsTr("EuroSCORE II")
		description:	qsTr("Results of studies assessing the discrimination and calibration performance of EuroSCORE II in patients undergoing coronary artery bypass grafting. <br><br> The example JASP file demonstrates the use of a meta-analysis of prediction model performance with concordance (C-) statistics. <br><br> <i> Data set retrieved from the R package metamisc. </i>")
		path:			"examples/EuroSCORE II.jasp"
		dataFile:		"examples/EuroSCORE II.csv"
	}

	DataFile
	{
		name:			qsTr("Precognition")
		description:	qsTr("Summary of estimates from the infamous 2011 article `Feeling the future: Experimental evidence for anomalous retroactive influences on cognition and affect' by Daryl J. Bem. <br><br> The example JASP file demonstrates the use of a PET-PEESE publication bias adjustment.<br><br> <i> Data set retrieved from the R package RoBMA. </i>")
		path:			"examples/Precognition.jasp"
		dataFile:		"examples/Precognition.csv"
	}

	DataFile
	{
		name:			qsTr("Acculturation Mismatch and Intergenerational Cultural Conflict")
		description:	qsTr("A meta-analytic data set on the relationship between acculturation mismatch and intergenerational cultural conflict. <br><br> The example JASP file demonstrates the use and reporting of PET-PEESE, selection models, and Robust Bayesian meta-analysis.<br><br> <i>Data obtained from Lui (2015).</i>")
		path:			"examples/Acculturation Mismatch and Intergenerational Cultural Conflict.jasp"
		dataFile:		"examples/Acculturation Mismatch and Intergenerational Cultural Conflict.csv"
	}
}
