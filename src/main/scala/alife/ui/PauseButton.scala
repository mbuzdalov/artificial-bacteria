package alife.ui

import alife.util.SwingEx

import java.awt.Color
import java.util.concurrent.atomic.AtomicReference
import javax.swing.{BorderFactory, JButton}

/**
 * This is a square pause button which can be in one of the following states:
 * `Running`, `Paused` or `Finished`, with icons corresponding to what will happen if one clicks the button.
 * The button in the `Running` or `Paused` states will be enabled, and in the `Finished` state it will be disabled.
 * 
 * @param size the button size.
 * @param initialState the initial state.
 */
class PauseButton(size: Int, initialState: PauseButton.State) extends JButton:
  import PauseButton.State
  
  private val pauseIcon = createPauseIcon(Color.BLACK)
  private val pausePressedIcon = createPauseIcon(Color.DARK_GRAY)
  private val resumeIcon = createPlayIcon(Color.BLACK)
  private val resumePressedIcon = createPlayIcon(Color.DARK_GRAY)
  private val finishedIcon = createFinishedIcon(Color.BLACK)
  private val finishedPressedIcon = createFinishedIcon(Color.DARK_GRAY)
  
  private val state = AtomicReference[State]()
  
  private def setGUIForState(newState: State): Unit =
    newState match
      case State.Running =>
        setIcon(pauseIcon)
        setPressedIcon(pausePressedIcon)
        setEnabled(true)
      case State.Paused =>
        setIcon(resumeIcon)
        setPressedIcon(resumePressedIcon)
        setEnabled(true)
      case State.Finished =>
        setIcon(finishedIcon)
        setPressedIcon(finishedPressedIcon)
        setEnabled(false)
  
  /**
   * Sets a new state for the button. This method can be called from any thread.
   * @param newState the new state.
   */
  def setState(newState: State): Unit =
    val oldState = state.getAndSet(newState)
    if oldState != newState then SwingEx.invokeInSwingOrLater(setGUIForState(newState))
  
  /**
   * Tests whether the button is paused. This will return `true` also when the button is in the `Finished` state.
   * This method can be called from any thread.
   * @return true if paused or finished, false if not paused.
   */
  def isPaused: Boolean = state.get() != State.Running
  
  setBorder(BorderFactory.createEmptyBorder())
  setState(initialState)
  addActionListener: ev =>
    val newState = state.get() match
      case State.Running => State.Paused
      case State.Paused => State.Running
      case State.Finished => State.Finished
      // the latter may happen if state was set to Finished after the mouse click has happened,
      // but before it arrived here
    setState(newState)  
  
  private def createPauseIcon(bg: Color) = ProceduralImages.createIcon(size, size): g =>
    ProceduralImages.drawPause(g, size, bg, Color.BLUE.darker())
    ProceduralImages.drawDarkGrayBorder(g, size)
  
  private def createPlayIcon(bg: Color) = ProceduralImages.createIcon(size, size): g =>
    ProceduralImages.drawPlay(g, size, bg, Color.GREEN.darker())
    ProceduralImages.drawDarkGrayBorder(g, size)
  
  private def createFinishedIcon(bg: Color) = ProceduralImages.createIcon(size, size): g =>
    ProceduralImages.drawStop(g, size, bg, Color.RED.darker(), Color.WHITE)
    ProceduralImages.drawDarkGrayBorder(g, size)

object PauseButton:
  /**
   * The state of the pause button, one of: `Running`, `Paused` or `Finished`.
   */
  enum State:
    case Running, Paused, Finished
