package alife.ui

import alife.Field
import alife.sound.{DefaultSynthesizer, SoundWriterJob}
import alife.util.SwingEx

import java.awt.Color
import java.util.concurrent.atomic.AtomicBoolean
import javax.swing.{BorderFactory, JRadioButton}

/**
 * This is a UI control that also encapsulates a sound writer job and thread.
 * Currently, this is implemented as a single button. 
 * @param size the size of the button.
 * @param initiallyOn whether the sound should be initially on.
 */
class SoundButton(size: Int, initiallyOn: Boolean) extends JRadioButton:
  private val configOn = SoundWriterJob.Config(true, 48000, 128)
  private val configOff = SoundWriterJob.Config(false, 48000, 128)
  private val soundWriter = SoundWriterJob(DefaultSynthesizer, if initiallyOn then configOn else configOff)
  private val soundThread = Thread(soundWriter, "Sound thread")
  private val wasShutDown = AtomicBoolean(false)
  
  /**
   * Sets the given `field` to be the data source for sound generation.
   * This method can be called from any thread.
   * @param field the field to use for sound generation.
   */
  def setField(field: Field): Unit =
    if wasShutDown.get() then throw IllegalStateException("The sound system has been shut down")
    soundWriter.setField(field)
  
  /**
   * Clears the field. Effectively silences the sound, but does not turn off the sound pipe.
   * This method can be called from any thread.
   */
  def clearField(): Unit =
    if wasShutDown.get() then throw IllegalStateException("The sound system has been shut down")
    soundWriter.clearField()
  
  /**
   * Completely shuts down the sound subsystem.
   * Also makes the button unselected and disabled.
   * This method can be called from any thread.
   */
  def shutdownSound(): Unit =
    if wasShutDown.get() then throw IllegalStateException("The sound system has been shut down")
    SwingEx.invokeInSwingOrLater:
      setSelected(false)
      setEnabled(false)
    soundWriter.close()
    wasShutDown.set(true)
  
  soundThread.start()
  setIcon(createSoundDisabledIcon())
  setSelectedIcon(createSoundEnabledIcon(Color.BLACK))
  setPressedIcon(createSoundEnabledIcon(Color.DARK_GRAY))
  setBorder(BorderFactory.createEmptyBorder())
  setSelected(initiallyOn)
  addActionListener: ev => 
    if wasShutDown.get() then
      setSelected(false)
      setEnabled(false)
    else soundWriter.setConfig(if isSelected then configOn else configOff)
  
  private def createSoundEnabledIcon(bg: Color) = ProceduralImages.createIcon(size, size): g =>
    ProceduralImages.drawSpeaker(g, size, bg, Color.LIGHT_GRAY)
    ProceduralImages.drawDarkGrayBorder(g, size)
  
  private def createSoundDisabledIcon() = ProceduralImages.createIcon(size, size): g =>
    ProceduralImages.drawSpeaker(g, size, Color.BLACK, Color.DARK_GRAY)
    g.setColor(Color.LIGHT_GRAY)
    g.drawLine(0, size - 1, size - 1, 0)
    ProceduralImages.drawDarkGrayBorder(g, size)
