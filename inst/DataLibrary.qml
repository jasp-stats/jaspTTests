import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("Directed Reading Activities")
		description:	qsTr("Reading performance of two groups of pupils - one control group and one group that was given Directed Reading Activities. <br><br> The example JASP file demonstrates the use of an independent samples t-test.<br><br> <i>Data from Moore, McCabe, & Craig.</i>")
		path:			"examples/Directed Reading Activities.jasp"
		dataFile:		"examples/Directed Reading Activities.csv"
	}

	DataFile
	{
		name:			qsTr("Eye Movements")
		description:	qsTr("The number of correctly recalled words by two groups of participants - during the retention interval, one group was instructed to fixate on a centrally presented dot <br><br> The example JASP file demonstrates the use of a Bayesian independent samples t-test.<br><br> <i>Subset of the data reported in Matzke et al. (2015).</i>")
		path:			"examples/Eye Movements.jasp"
		dataFile:		"examples/Eye Movements.csv"
	}

	DataFile
	{
		name:			qsTr("Invisibility Cloak")
		description:	qsTr("The number of mischievous acts committed by two groups of people, those with and those without an invisibility cloak. <br><br> The example JASP file demonstrates the use of an independent samples t-test.<br><br> <i>Fictional data from Andy Field.</i>")
		path:			"examples/Invisibility Cloak.jasp"
		dataFile:		"examples/Invisibility Cloak.csv"
	}

	DataFile
	{
		name:			qsTr("Kitchen Rolls")
		description:	qsTr("Openness to Experience scores for two groups of students - while filling out the personality questionnaire, both groups rotated a kitchen roll with their hands (one group clockwise, the other group counterclockwise). <br><br> The example JASP file demonstrates the use of a Bayesian and frequentist versions of independent samples t-test.<br><br> <i>Data reported in Wagenmakers et al. (2015).</i>")
		path:			"examples/Kitchen Rolls.jasp"
		dataFile:		"examples/Kitchen Rolls.csv"
	}

	DataFile
	{
		name:			qsTr("Moon and Aggression")
		description:	qsTr("The number of disruptive behaviors by dementia patients during two different phases of the lunar cycle. <br><br> The example JASP file demonstrates the use of a paired samples t-test.<br><br> <i>Data from Moore, McCabe, & Craig.</i>")
		path:			"examples/Moon and Aggression.jasp"
		dataFile:		"examples/Moon and Aggression.csv"
	}

	DataFile
	{
		name:			qsTr("Stereograms")
		description:	qsTr("The time it took two groups of participants to see the objects hidden in a stereogram - one group received advance information about the scene, the other group did not. <br><br> The example JASP file demonstrates the use of a Bayesian independent samples t-test.<br><br> <i>Data reported in Frisby & Clatworthy (1975).</i>")
		path:			"examples/Stereograms.jasp"
		dataFile:		"examples/Stereograms.csv"
	}

	DataFile
	{
		name:			qsTr("Weight Gain")
		description:	qsTr("Weight of 16 participants before and after an eight-week period of excessive calorie intake. <br><br> The example JASP file demonstrates the use of a one sample t-test.<br><br> <i>Data from Moore, McCabe, & Craig.</i>")
		path:			"examples/Weight Gain.jasp"
		dataFile:		"examples/Weight Gain.csv"
	}

	DataFile
	{
		name:			qsTr("Missing Data")
		description:	qsTr("Synthetic data with missing values. <br><br> The example JASP file demonstrates the use of missing values.<br><br> <i>Fictional data from Alexander Ly.</i>")
		path:			"examples/Missing Data.jasp"
		dataFile:		"examples/Missing Data.csv"
	}
}
