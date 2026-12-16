package alife

import alife.art.ProceduralImages
import alife.persistence.{PersistorFactory, SingleSourcePersistor}
import alife.sound.{DefaultSynthesizer, SoundWriterJob}
import alife.util.Loops.*
import alife.util.{DelayGate, SwingEx}

import java.awt.*
import java.awt.event.{ActionEvent, MouseAdapter, MouseEvent}
import java.io.FileReader
import java.nio.file.Paths
import java.util.concurrent.LinkedBlockingDeque
import java.util.concurrent.atomic.AtomicBoolean
import java.util.{Locale, Properties}
import javax.swing.*
import scala.annotation.tailrec

/**
 * A first attempt to run the bacteria system
 */
object Main:
  // these are removed from the config
  // ideally to be configured from UI; to be implemented later
  private val soundFrequency = 48000f
  private val soundBufferSize = 128
  
  private def loadProperties(args: Array[String]): Properties =
    val properties = Properties()
    val fileName = if args.length == 0 then "config.properties" else args(0)
    val propReader = FileReader(fileName)
    properties.load(propReader)
    propReader.close()
    properties

  private def brush(fontSize: Int, label: JLabel): JLabel =
    label.setForeground(Color.WHITE)
    label.setFont(label.getFont.deriveFont(fontSize.toFloat))
    label.setAlignmentX(Component.LEFT_ALIGNMENT)
    label

  private def brush(fontSize: Int, button: JToggleButton): JToggleButton =
    button.setFont(button.getFont.deriveFont(fontSize.toFloat))
    button

  private def wellAlignedBox(textWidth: Int, fontSize: Int): Component =
    val dim = Dimension(textWidth, fontSize)
    val rv = Box.Filler(dim, dim, dim)
    rv.setAlignmentX(Component.LEFT_ALIGNMENT)
    rv

  private def makeMonotoneIcon(size: Int, color: Color): Icon = new Icon:
    override def getIconWidth: Int = size
    override def getIconHeight: Int = size
    override def paintIcon(c: Component, g: Graphics, x: Int, y: Int): Unit =
      g.setColor(color)
      g.fillRect(x, y, size, size)

  private class StatText(fontSize: Int, prefix: String) extends JLabel:
    brush(fontSize, this)
    def setValue(suffix: String): Unit = setText(prefix + suffix)

  private def drawDarkGrayBorder(g: Graphics2D, size: Int): Unit =
    g.setColor(Color.DARK_GRAY)
    g.drawRect(0, 0, size - 1, size - 1)
  
  private def createSoundEnabledIcon(size: Int, bg: Color) = ProceduralImages.createIcon(size, size): g =>
    ProceduralImages.drawSpeaker(g, size, bg, Color.LIGHT_GRAY)
    drawDarkGrayBorder(g, size)
  
  private def createSoundDisabledIcon(size: Int) = ProceduralImages.createIcon(size, size): g =>
    ProceduralImages.drawSpeaker(g, size, Color.BLACK, Color.DARK_GRAY)
    g.setColor(Color.LIGHT_GRAY)
    g.drawLine(0, size - 1, size - 1, 0)
    drawDarkGrayBorder(g, size)
  
  private def createRestartIcon(size: Int, bg: Color) = ProceduralImages.createIcon(size, size): g =>
    ProceduralImages.drawRefresh(g, size, bg, Color.RED.darker())
    drawDarkGrayBorder(g, size)
  
  private def createPauseIcon(size: Int, bg: Color) = ProceduralImages.createIcon(size, size): g =>
    ProceduralImages.drawPause(g, size, bg, Color.BLUE.darker())
    drawDarkGrayBorder(g, size)
  
  private def createPlayIcon(size: Int, bg: Color) = ProceduralImages.createIcon(size, size): g =>
    ProceduralImages.drawPlay(g, size, bg, Color.GREEN.darker())
    drawDarkGrayBorder(g, size)
  
  private def createFinishedIcon(size: Int, bg: Color) = ProceduralImages.createIcon(size, size): g =>
    ProceduralImages.drawStop(g, size, bg, Color.RED.darker(), Color.WHITE)
    drawDarkGrayBorder(g, size)
  
  @tailrec
  private def drainClickQueue(queue: LinkedBlockingDeque[(Simulation, StepStatistics) => Unit],
                              context: Simulation, stats: StepStatistics): Unit =
    val next = queue.pollFirst()
    if next != null then
      next.apply(context, stats)
      drainClickQueue(queue, context, stats)

  def main(args: Array[String]): Unit =
    System.setProperty("awt.useSystemAAFontSettings", "on")
    System.setProperty("swing.aatext", "true")
    val properties = loadProperties(args)

    val msg = Messages(properties.getProperty("language"))

    val config = Config.parse(properties)
    val compatibleMonster = Monsters.chooseFor(config.actions)
    
    val textWidth = properties.getProperty("textWidth").toInt
    val fontSize = properties.getProperty("fontSize").toInt

    val smallRadius = properties.getProperty("smallRadius").toInt
    val largeRadius = properties.getProperty("largeRadius").toInt
    val enableGenomeDumping = properties.getProperty("enableGenomeDumping").toBoolean
    val enableLegend = properties.getProperty("enableLegend").toBoolean
    val legendIsOnRight = properties.getProperty("legendIsOnRight").toBoolean
    val autoPause = properties.getProperty("autoPause").toInt
    
    val persistorFactory: Option[PersistorFactory] = properties.getProperty("persistence") match
      case "None" => None
      case s"SingleRun(\"$filename\", $mode)" =>
        val path = Paths.get(filename)
        val theMode = mode match
          case "read" => SingleSourcePersistor.Mode.Read
          case "append" => SingleSourcePersistor.Mode.Append
          case "validate" => SingleSourcePersistor.Mode.Validate
          case other => throw IllegalArgumentException(s"Unknown mode for 'persistence = SingleRun': '$other'")
        Some(PersistorFactory.SingleFileFactory(path, theMode))
      case s"ChecksumDir(\"$filename\", $mode)" =>
        val path = Paths.get(filename)
        val theMode = mode match
          case "read" => SingleSourcePersistor.Mode.Read
          case "append" => SingleSourcePersistor.Mode.Append
          case "validate" => SingleSourcePersistor.Mode.Validate
          case other => throw IllegalArgumentException(s"Unknown mode for 'persistence = ChecksumDir': '$other'")
        Some(PersistorFactory.ChecksumBasedFileFactory(path, theMode))
      case other => throw IllegalArgumentException(s"Unknown value for 'persistence': '$other'")
    end persistorFactory
    
    val fieldDelayGate = DelayGate()
    val simulationDelayGate = DelayGate()
    val labelDelayGate = DelayGate()
    
    val view = FieldVisualizer(config.fieldWidth, config.fieldHeight, fieldDelayGate)
    view.setBackground(Color.BLACK)

    val rightPane = JPanel()
    rightPane.setLayout(BoxLayout(rightPane, BoxLayout.PAGE_AXIS))
    rightPane.setBackground(Color.BLACK)
    rightPane.setBorder(BorderFactory.createLineBorder(Color.BLACK, 10))

    rightPane.add(brush(fontSize, JLabel(msg.legend)))
    rightPane.add(brush(fontSize, JLabel(msg.legendForBacteria, makeMonotoneIcon(fontSize, Color.RED), SwingConstants.LEADING)))
    rightPane.add(brush(fontSize, JLabel(msg.legendForFood, makeMonotoneIcon(fontSize, Color.GREEN), SwingConstants.LEADING)))
    rightPane.add(brush(fontSize, JLabel(msg.legendForJunk, makeMonotoneIcon(fontSize, Color.BLUE), SwingConstants.LEADING)))
    rightPane.add(brush(fontSize, JLabel(msg.legendForSelection, makeMonotoneIcon(fontSize, Color.MAGENTA), SwingConstants.LEADING)))
    rightPane.add(wellAlignedBox(textWidth, fontSize))

    val statTime = StatText(fontSize, msg.statsTimePassed)
    val statSimFPS = StatText(fontSize, msg.statsSimulationFPS)
    val statVisFPS = StatText(fontSize, msg.statsVisualizationFPS)
    val statNBacteria = StatText(fontSize, msg.statsCountAlive)
    val statNMonsters = StatText(fontSize, msg.statsCountMonsters)
    val statSumEnergy = StatText(fontSize, msg.statsFood)

    rightPane.add(brush(fontSize, JLabel(msg.statsOverall)))
    rightPane.add(statTime)
    rightPane.add(statSimFPS)
    rightPane.add(statVisFPS)
    rightPane.add(statNBacteria)
    rightPane.add(statNMonsters)
    rightPane.add(statSumEnergy)
    rightPane.add(wellAlignedBox(textWidth, fontSize))
    
    val statAverageHealth = StatText(fontSize, msg.statsHealth)
    val statAverageGenome = StatText(fontSize, msg.statsGenomeLength)
    val statAverageInstructions = StatText(fontSize, msg.statsNecessaryInstructions)
    val statAverageInstrRatio = StatText(fontSize, msg.statsNecessaryInstructionRatio)

    rightPane.add(brush(fontSize, JLabel(msg.statsAverage)))
    rightPane.add(statAverageHealth)
    rightPane.add(statAverageGenome)
    rightPane.add(statAverageInstructions)
    rightPane.add(statAverageInstrRatio)
    rightPane.add(wellAlignedBox(textWidth, fontSize))
    
    val statMaxLifeSpan = StatText(fontSize, msg.statsLifeSpan)
    val statMaxHealth = StatText(fontSize, msg.statsHealth)
    val statMaxGenome = StatText(fontSize, msg.statsGenomeLength)
    val statMaxChildren = StatText(fontSize, msg.statsNumChildren)
    val statMaxDistance = StatText(fontSize, msg.statsDistanceTravelled)
    val statMaxSpeed = StatText(fontSize, msg.statsSpeed)

    rightPane.add(brush(fontSize, JLabel(msg.statsMaximum)))
    rightPane.add(statMaxHealth)
    rightPane.add(statMaxLifeSpan)
    rightPane.add(statMaxGenome)
    rightPane.add(statMaxChildren)
    rightPane.add(statMaxDistance)
    rightPane.add(statMaxSpeed)
    rightPane.add(wellAlignedBox(textWidth, fontSize))

    val actionStats = config.actions.map(a => StatText(fontSize, s"${a.toString}: "))

    rightPane.add(brush(fontSize, JLabel(msg.statsActions)))
    for a <- actionStats do rightPane.add(a)
    rightPane.add(wellAlignedBox(textWidth, fontSize))

    val mouseDoNothing = brush(fontSize, JToggleButton(msg.mouseClickNothing))
    val mouseSmallFood = brush(fontSize, JToggleButton(msg.mouseClickFoodSmall))
    val mouseLargeFood = brush(fontSize, JToggleButton(msg.mouseClickFoodLarge))
    val mouseSmallDestroy = brush(fontSize, JToggleButton(msg.mouseClickNukeSmall))
    val mouseLargeDestroy = brush(fontSize, JToggleButton(msg.mouseClickNukeLarge))
    val mouseDumpGenome = brush(fontSize, JToggleButton(msg.mouseClickPrintGenome))
    val mousePutMonster = brush(fontSize, JToggleButton(msg.mouseClickAddMonster))
    
    mousePutMonster.setEnabled(compatibleMonster.nonEmpty)

    val clickCommands = LinkedBlockingDeque[(Simulation, StepStatistics) => Unit]()
    val mouseClickGroup = ButtonGroup()
    mouseClickGroup.add(mouseDoNothing)
    if enableGenomeDumping then mouseClickGroup.add(mouseDumpGenome)
    mouseClickGroup.add(mouseSmallFood)
    mouseClickGroup.add(mouseLargeFood)
    mouseClickGroup.add(mouseSmallDestroy)
    mouseClickGroup.add(mouseLargeDestroy)
    mouseClickGroup.add(mousePutMonster)
    mouseDoNothing.setSelected(true)

    rightPane.add(brush(fontSize, JLabel(msg.mouseClick)))
    rightPane.add(mouseDoNothing)
    if enableGenomeDumping then rightPane.add(mouseDumpGenome)
    rightPane.add(mouseSmallFood)
    rightPane.add(mouseLargeFood)
    rightPane.add(mouseSmallDestroy)
    rightPane.add(mouseLargeDestroy)
    rightPane.add(mousePutMonster)
    rightPane.add(wellAlignedBox(textWidth, fontSize))

    var lastMagentaLabel = 0

    val magentaNone = brush(fontSize, JToggleButton(new AbstractAction(msg.highlightNothing) {
      override def actionPerformed(e: ActionEvent): Unit = view.setMagentaLabel(-2)
    }))
    val magentaMonster = brush(fontSize, JToggleButton(new AbstractAction(msg.highlightMonsters) {
      override def actionPerformed(e: ActionEvent): Unit = view.setMagentaLabel(-1)
    }))
    val magentaLongestGenome = brush(fontSize, JToggleButton(new AbstractAction(msg.highlightLongest) {
      override def actionPerformed(e: ActionEvent): Unit =
        lastMagentaLabel += 1
        view.setMagentaLabel(lastMagentaLabel)
        clickCommands.addLast((e, _) => e.field.findAndMarkLongestGenome(lastMagentaLabel))
    }))
    val magentaMostProductive = brush(fontSize, JToggleButton(new AbstractAction(msg.highlightMaxChildren) {
      override def actionPerformed(e: ActionEvent): Unit =
        lastMagentaLabel += 1
        view.setMagentaLabel(lastMagentaLabel)
        clickCommands.addLast((e, _) => e.field.findAndMarkMostProductive(lastMagentaLabel))
    }))
    val magentaFastest = brush(fontSize, JToggleButton(new AbstractAction(msg.highlightFastest) {
      override def actionPerformed(e: ActionEvent): Unit =
        lastMagentaLabel += 1
        view.setMagentaLabel(lastMagentaLabel)
        clickCommands.addLast((e, _) => e.field.findAndMarkFastest(lastMagentaLabel))
    }))

    val magentaGroup = ButtonGroup()
    magentaGroup.add(magentaNone)
    magentaGroup.add(magentaMonster)
    magentaGroup.add(magentaLongestGenome)
    magentaGroup.add(magentaMostProductive)
    magentaGroup.add(magentaFastest)
    magentaMonster.setSelected(true)

    rightPane.add(brush(fontSize, JLabel(msg.highlight)))
    rightPane.add(magentaNone)
    rightPane.add(magentaMonster)
    rightPane.add(magentaLongestGenome)
    rightPane.add(magentaMostProductive)
    rightPane.add(magentaFastest)
    rightPane.add(Box.createVerticalGlue())

    val lowerButtonPane = JPanel()
    lowerButtonPane.setLayout(BoxLayout(lowerButtonPane, BoxLayout.LINE_AXIS))
    lowerButtonPane.setAlignmentX(Component.LEFT_ALIGNMENT)
    
    val pauseIcon = createPauseIcon(64, Color.BLACK)
    val pausePressedIcon = createPauseIcon(64, Color.DARK_GRAY)
    val resumeIcon = createPlayIcon(64, Color.BLACK)
    val resumePressedIcon = createPlayIcon(64, Color.DARK_GRAY)
    val finishedIcon = createFinishedIcon(64, Color.BLACK)
    val finishedPressedIcon = createFinishedIcon(64, Color.DARK_GRAY)
    val paused = AtomicBoolean(false)
    val pauseButton = JButton()
    pauseButton.setBorder(BorderFactory.createEmptyBorder())
    pauseButton.setIcon(pauseIcon)
    pauseButton.setPressedIcon(pausePressedIcon)
    
    enum PausedState:
      case Running, Paused, Finished
    
    def executePause(newPaused: PausedState): Unit = newPaused match
      case PausedState.Running =>
        paused.set(false)
        pauseButton.setIcon(pauseIcon)
        pauseButton.setPressedIcon(pausePressedIcon)
        pauseButton.setEnabled(true)
      case PausedState.Paused =>
        paused.set(true)
        pauseButton.setIcon(resumeIcon)
        pauseButton.setPressedIcon(resumePressedIcon)
        pauseButton.setEnabled(true)
      case PausedState.Finished =>
        paused.set(true)
        pauseButton.setIcon(finishedIcon)
        pauseButton.setPressedIcon(finishedPressedIcon)
        pauseButton.setEnabled(false)
    
    pauseButton.addActionListener: ev =>
      executePause(if paused.get() then PausedState.Running else PausedState.Paused)
    
    lowerButtonPane.add(pauseButton)
    
    val restartButton = JButton(createRestartIcon(64, Color.BLACK))
    restartButton.setPressedIcon(createRestartIcon(64, Color.DARK_GRAY))
    val restarted = AtomicBoolean(false)
    restartButton.setBorder(BorderFactory.createEmptyBorder())
    restartButton.addActionListener: ev =>
      lastMagentaLabel = 0
      mouseDoNothing.setSelected(true)
      magentaMonster.setSelected(true)
      restarted.set(true)
      executePause(PausedState.Running)

    lowerButtonPane.add(restartButton)
    
    val soundToggleButton = JRadioButton()
    soundToggleButton.setIcon(createSoundDisabledIcon(64))
    soundToggleButton.setSelectedIcon(createSoundEnabledIcon(64, Color.BLACK))
    soundToggleButton.setPressedIcon(createSoundEnabledIcon(64, Color.DARK_GRAY))
    soundToggleButton.setBorder(BorderFactory.createEmptyBorder())
    soundToggleButton.setSelected(false)
    lowerButtonPane.add(soundToggleButton)

    rightPane.add(lowerButtonPane)
    
    val mouseClickHandler = new MouseAdapter:
      override def mouseClicked(e: MouseEvent): Unit =
        view.translate(e.getX, e.getY) match
          case None => // clicked outside the field
          case Some((x, y)) =>
            // Interactive actions shall check whether they can be performed, because this may change on the fly
            if mouseSmallFood.isSelected
              then clickCommands.addLast: (e, s) =>
                if e.canPerformInteractions
                  then e.increaseFood(x, y, smallRadius, s.maxFood * 1.05)
            if mouseLargeFood.isSelected
              then clickCommands.addLast: (e, s) =>
                if e.canPerformInteractions
                  then e.increaseFood(x, y, largeRadius, s.maxFood * 1.05)
            if mouseSmallDestroy.isSelected
              then clickCommands.addLast: (e, _) =>
                if e.canPerformInteractions
                  then e.eraseEverything(x, y, smallRadius)
            if mouseLargeDestroy.isSelected
              then clickCommands.addLast: (e, _) =>
                if e.canPerformInteractions
                  then e.eraseEverything(x, y, largeRadius)
            if mousePutMonster.isSelected
              then clickCommands.addLast: (e, _) =>
                if e.canPerformInteractions
                  then e.placeMonster(x, y, compatibleMonster.get)
          
            // Dumping the genome is an exception to that because it does not modify the state
            if mouseDumpGenome.isSelected
              then clickCommands.addLast: (e, _) =>
                e.findAndDumpClosestIndividual(x, y, 21) match
                  case Some(ind) => println(ind.genome.mkString("IArray(", ", ", ")"))
                  case None => println("No bacteria nearby")
    
    view.addMouseListener(mouseClickHandler)

    val window = JFrame(msg.title)
    window.setDefaultCloseOperation(WindowConstants.DISPOSE_ON_CLOSE)
    window.setLayout(BorderLayout())
    window.add(view, BorderLayout.CENTER)
    if enableLegend then window.add(rightPane, if legendIsOnRight then BorderLayout.LINE_END else BorderLayout.LINE_START)
    window.setExtendedState(Frame.MAXIMIZED_BOTH)
    window.setUndecorated(true)
    window.setVisible(true)

    val soundWriter = SoundWriterJob(DefaultSynthesizer, SoundWriterJob.Config(false, soundFrequency, soundBufferSize))
    val soundThread = Thread(soundWriter, "Sound thread")
    soundThread.start()
    soundToggleButton.addActionListener: ev =>
      val oldConfig = soundWriter.getConfig
      val newConfig = oldConfig.copy(enabled = soundToggleButton.isSelected)
      soundWriter.setConfig(newConfig)

    fieldDelayGate.reset()
    labelDelayGate.reset()
    simulationDelayGate.reset()
    
    fieldDelayGate.setDelay(1e-2) // somewhat of a failsafe: the actual FPS on a commodity display cannot be 1000
    labelDelayGate.setDelay(1e-2) // same
    
    inline def waitUntilUnpausedOrDead(): Unit =
      while paused.get() && window.isVisible do Thread.sleep(100)
      fieldDelayGate.reset()
      labelDelayGate.reset()
      simulationDelayGate.reset()
    
    inline def newSimulation(): Simulation =
      Simulation(config, persistorFactory)
    
    @tailrec
    def work(sim: Simulation): Unit = if !window.isVisible then
      sim.close()
      soundWriter.clearField()
      soundWriter.close()
    else if restarted.getAndSet(false) then
      sim.close()
      view.resetState()
      work(newSimulation())
    else if !sim.canContinue then
      executePause(PausedState.Finished)
      waitUntilUnpausedOrDead()
      work(sim) // will get closed and replaced in either of the two top cases
    else
      soundWriter.setField(sim.field)
      
      val stepStats = simulationDelayGate.runOrWait(sim.simulationStep())

      // Buttons related to interactive actions are enabled or disabled based on whether interactive actions are enabled
      mouseSmallFood.setEnabled(sim.canPerformInteractions)
      mouseLargeFood.setEnabled(sim.canPerformInteractions)
      mouseSmallDestroy.setEnabled(sim.canPerformInteractions)
      mouseLargeDestroy.setEnabled(sim.canPerformInteractions)
      mousePutMonster.setEnabled(sim.canPerformInteractions)
      
      val effectiveFPS = 1.0 / simulationDelayGate.lastExecutionFinishDelta
      val visualFPS = 1.0 / fieldDelayGate.lastExecutionFinishDelta
      view.fetchField(sim.field)
      
      drainClickQueue(clickCommands, sim, stepStats)
      labelDelayGate.runOrSkip:
        SwingEx.invokeLater:
          def displayDouble(v: Double): String = if v.isNaN then "--" else String.format(Locale.US, "%.2f", v)
          
          statTime.setValue(stepStats.iteration.toString)
          statSimFPS.setValue(displayDouble(effectiveFPS))
          statVisFPS.setValue(displayDouble(visualFPS))
          statNBacteria.setValue(stepStats.numberOfBacteria.toString)
          statMaxGenome.setValue(stepStats.maxGenomeSize.toString)
  
          loopFromUntil(0, actionStats.length): i =>
            actionStats(i).setValue(stepStats.actionCounts(i).toString)
  
          statNMonsters.setValue(stepStats.nMonsters.toString)
          statAverageHealth.setValue(displayDouble(stepStats.averageHealth))
          statAverageGenome.setValue(displayDouble(stepStats.averageGenomeSize))
          statAverageInstructions.setValue(displayDouble(stepStats.avgNecessaryInstructions))
          statAverageInstrRatio.setValue(displayDouble(stepStats.avgNecessaryInstructionRatio))
          statMaxHealth.setValue(displayDouble(stepStats.maximalHealth))
          statSumEnergy.setValue(displayDouble(stepStats.totalFood))
          statMaxSpeed.setValue(displayDouble(stepStats.maxSpeed))
          statMaxChildren.setValue(stepStats.maxChildren.toString)
          statMaxDistance.setValue(stepStats.maxTravelDistance.toString)
          statMaxLifeSpan.setValue(stepStats.maxLife.toString)
      
      if autoPause > 0 && stepStats.iteration % autoPause == 0 then
        SwingEx.invokeAndWait:
          executePause(PausedState.Paused)
      
      if paused.get() then waitUntilUnpausedOrDead()

      work(sim)
    end work
    
    work(newSimulation())
  end main
