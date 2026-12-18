package alife.ui

import alife.{Config, Individual}

import javax.swing.{JOptionPane, JTextArea}

object IndividualViewer:
  def view(ind: Individual, config: Config): Unit =
    if ind == null
    then JOptionPane.showMessageDialog(null, "There is no individual", "Individual viewer", JOptionPane.ERROR_MESSAGE)
    else
      val text = JTextArea()
      text.append(s"ID: ${ind.id}\n")
      text.append(s"Health: ${ind.health}\n")
      text.append(s"Genome:\n")
      ind.genome.foreach(i => text.append(s"  $i\n"))
      text.append(s"Total genome size: ${ind.genome.length}\n")
      text.append(s"  Of which necessary: ${ind.necessaryInstructions(config)}\n")
      JOptionPane.showMessageDialog(null, text, "Individual viewer", JOptionPane.INFORMATION_MESSAGE)
