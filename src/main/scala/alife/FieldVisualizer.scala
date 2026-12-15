package alife

import alife.FieldVisualizer.StateBuffers
import alife.util.DelayGate
import alife.util.Loops.*

import java.awt.event.{MouseAdapter, MouseEvent, MouseWheelEvent}
import java.awt.geom.{AffineTransform, Point2D}
import java.awt.{Color, Graphics, Graphics2D}
import java.awt.image.BufferedImage
import java.util.concurrent.atomic.AtomicBoolean
import javax.swing.JPanel
import scala.util.chaining.scalaUtilChainingOps

class FieldVisualizer(width: Int, height: Int, delayGate: DelayGate) extends JPanel:
  private val (intermediateWidth, intermediateHeight, unscaled2intermediate) = if width < height
    then (width.toDouble / height, 1.0, 1.0 / height)
    else (1.0, height.toDouble / width, 1.0 / width)
    
  private val viewportTransform = AffineTransform()
  private val unscaledToIntermediateTransform = AffineTransform
    .getScaleInstance(unscaled2intermediate, unscaled2intermediate)
    .tap(_.translate(-width / 2.0, -height / 2.0))
  private val clickUntransform = AffineTransform()
  
  private val unscaledImage = BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB)
  private var overallocatedScaledImage = BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB)
  private var magentaLabel = -1
  private val buffers = StateBuffers(width, height)
  
  private val painter = new Runnable:
    private val intermediateToPanelTransform = AffineTransform()
    override def run(): Unit =
      loopForever:
        delayGate.runOrWait:
          val compWidth = getWidth
          val compHeight = getHeight
          val minWidth = math.max(overallocatedScaledImage.getWidth, compWidth)
          val minHeight = math.max(overallocatedScaledImage.getHeight, compHeight)
          if overallocatedScaledImage.getWidth < minWidth || overallocatedScaledImage.getHeight < minHeight then
            val newWidth = math.max(2 * overallocatedScaledImage.getWidth, compWidth)
            val newHeight = math.max(2 * overallocatedScaledImage.getHeight, compHeight)
            overallocatedScaledImage = BufferedImage(newWidth, newHeight, BufferedImage.TYPE_INT_ARGB)
            
          setToIntermediateToPanelTransform(intermediateToPanelTransform)
          intermediateToPanelTransform.concatenate(viewportTransform)
          intermediateToPanelTransform.concatenate(unscaledToIntermediateTransform)
          
          buffers.forReadBuffer(_.upload(
            unscaledImage, overallocatedScaledImage,
            intermediateToPanelTransform, FieldVisualizer.this
          ))

  private val thread = Thread(painter, "Field Visualizer Painter Thread")
  thread.setDaemon(true)
  thread.start()
  
  private def setToIntermediateToPanelTransform(dest: AffineTransform): Unit =
    val compWidth = getWidth
    val compHeight = getHeight
    val upscale = math.min(compWidth / intermediateWidth, compHeight / intermediateHeight)
    dest.setToIdentity()
    dest.translate(compWidth / 2.0, compHeight / 2.0)
    dest.scale(upscale, upscale)
  
  private val viewportMover = new MouseAdapter():
    private val myTransformSpace = AffineTransform()
    private val myOldPoint, myNewPoint = Point2D.Double()
    private var oldMouseX, oldMouseY = -1
    private var beingDragged = false
    
    override def mousePressed(e: MouseEvent): Unit =
      beingDragged = true
      oldMouseX = e.getX
      oldMouseY = e.getY
    
    override def mouseReleased(e: MouseEvent): Unit =
      beingDragged = false
      oldMouseX = -1
      oldMouseY = -1
    
    override def mouseWheelMoved(e: MouseWheelEvent): Unit =
      myOldPoint.setLocation(e.getX, e.getY)
      setToIntermediateToPanelTransform(myTransformSpace)
      myTransformSpace.concatenate(viewportTransform)
      myTransformSpace.inverseTransform(myOldPoint, myOldPoint)
      val scale = math.exp(-e.getPreciseWheelRotation * 0.01)
      viewportTransform.translate(myOldPoint.x, myOldPoint.y)
      viewportTransform.scale(scale, scale)
      viewportTransform.translate(-myOldPoint.x, -myOldPoint.y)
      repaint()
      
    override def mouseDragged(e: MouseEvent): Unit =
      if beingDragged then
        if math.abs(oldMouseX - e.getX) + math.abs(oldMouseY - e.getY) > 2 then
          setToIntermediateToPanelTransform(myTransformSpace)
          myOldPoint.setLocation(oldMouseX, oldMouseY)
          myTransformSpace.inverseTransform(myOldPoint, myOldPoint)
          myNewPoint.setLocation(e.getX, e.getY)
          myTransformSpace.inverseTransform(myNewPoint, myNewPoint)
          viewportTransform.translate(myNewPoint.x - myOldPoint.x, myNewPoint.y - myOldPoint.y)
          oldMouseX = e.getX
          oldMouseY = e.getY
          repaint()
  
  addMouseListener(viewportMover)
  addMouseMotionListener(viewportMover)
  addMouseWheelListener(viewportMover)
  
  def setMagentaLabel(newMagentaLabel: Int): Unit = magentaLabel = newMagentaLabel

  def translate(x: Int, y: Int): Option[(Int, Int)] =
    setToIntermediateToPanelTransform(clickUntransform)
    clickUntransform.concatenate(viewportTransform)
    clickUntransform.concatenate(unscaledToIntermediateTransform)
    val pt = Point2D.Double(x + 0.5, y + 0.5)
    clickUntransform.inverseTransform(pt, pt)
    if pt.x >= 0 && pt.x <= width && pt.y >= 0 && pt.y <= height then
      Some(math.min(pt.x.toInt, width - 1), math.min(pt.y.toInt, height - 1))
    else None

  def resetState(): Unit = buffers.reset()
  def fetchField(field: Field): Unit = buffers.forWriteBuffer(_.fetch(field, magentaLabel))

  override def paintComponent(g: Graphics): Unit =
    super.paintComponent(g)
    overallocatedScaledImage.synchronized(g.drawImage(overallocatedScaledImage, 0, 0, null))

object FieldVisualizer:
  private class StateBuffer(w: Int, h: Int):
    private var maxDebris, maxHealth, maxFood = 0.0
    private val dhfSequence = Array.ofDim[Double](w * h * 3)
    private val magSequence = Array.ofDim[Boolean](w * h)
    private val resetFlag = AtomicBoolean(false)
    
    private def visualConversion(a: Double): Double = math.log1p(a * (math.E - 1))
    
    def reset(): Unit = resetFlag.set(true)
    
    def fetch(field: Field, magentaLabel: Int): Unit =
      require(field.width == w)
      require(field.height == h)

      if resetFlag.getAndSet(false) then
        maxDebris = 0.0
        maxHealth = 0.0
        maxFood = 0.0
      else
        maxDebris *= 0.95
        maxHealth *= 0.95
        maxFood *= 0.95
      end if
      
      var idx = 0
      loopFromUntil(0, field.height): y =>
        loopFromUntil(0, field.width): x =>
          val sq = field.getSquare(x, y)
          val ind = sq.individual
          val health = if ind != null then ind.health else 0.0
          val i3 = idx * 3
          dhfSequence(i3) = sq.debris
          dhfSequence(i3 + 1) = health
          dhfSequence(i3 + 2) = sq.food
          magSequence(idx) = ind != null && ind.label == magentaLabel
          idx += 1
          maxDebris = math.max(maxDebris, sq.debris)
          maxHealth = math.max(maxHealth, health)
          maxFood = math.max(maxFood, sq.food)

    private def paintUnscaledImage(unscaledImage: BufferedImage): Unit =
      var idx = 0
      loopFromUntil(0, h): y =>
        loopFromUntil(0, w): x =>
          val i3 = idx * 3
          val z = if magSequence(idx) then 0xffff00ff else
            val d = (visualConversion(dhfSequence(i3) / maxDebris) * 255).toInt
            val h = (visualConversion(dhfSequence(i3 + 1) / maxHealth) * 255).toInt
            val f = (visualConversion(dhfSequence(i3 + 2) / maxFood) * 255).toInt
            (h << 16) | (f << 8) | d | 0xff000000
          idx += 1
          unscaledImage.setRGB(x, y, z)

    private def transform(unscaledImage: BufferedImage, overallocatedScaledImage: BufferedImage,
                          transform: AffineTransform, compWidth: Int, compHeight: Int): Unit =
      if overallocatedScaledImage.getWidth >= compWidth && overallocatedScaledImage.getHeight >= compHeight then
        overallocatedScaledImage.synchronized:
          val g = overallocatedScaledImage.createGraphics().create(0, 0, compWidth, compHeight).asInstanceOf[Graphics2D]
          g.setColor(Color.BLACK)
          g.fillRect(0, 0, compWidth, compHeight)
          g.drawImage(unscaledImage, transform, null)
          g.dispose()
    
    def upload(unscaledImage: BufferedImage, overallocatedScaledImage: BufferedImage,
               tf: AffineTransform, component: JPanel): Unit =
      paintUnscaledImage(unscaledImage)
      transform(unscaledImage, overallocatedScaledImage, tf, component.getWidth, component.getHeight)
      component.repaint()

  private class StateBuffers(w: Int, h: Int):
    private var readBuffer, writeBuffer, doneBuffer = StateBuffer(w, h)
    private var readBufferBusy, anyChanges: Boolean = false
    
    def reset(): Unit =
      readBuffer.reset()
      writeBuffer.reset()
      doneBuffer.reset()
    
    inline def forReadBuffer[T](inline body: StateBuffer => T): T =
      val buff = acquireReadBuffer()
      val result = body(buff)
      releaseReadBuffer()
      result
    
    inline def forWriteBuffer[T](inline body: StateBuffer => T): T =
      val buff = acquireWriteBuffer()
      val result = body(buff)
      releaseWriteBuffer()
      result
    
    private def acquireReadBuffer(): StateBuffer = synchronized:
      assert(!readBufferBusy)
      while !anyChanges do
        wait()
      readBufferBusy = true
      if anyChanges then
        anyChanges = false
        val tmp = doneBuffer
        doneBuffer = readBuffer
        readBuffer = tmp
      readBuffer
      
    private def releaseReadBuffer(): Unit = synchronized:
      assert(readBufferBusy)
      readBufferBusy = false
      
    private def acquireWriteBuffer(): StateBuffer = synchronized(writeBuffer)
    
    private def releaseWriteBuffer(): Unit = synchronized:
      anyChanges = true
      val tmp = doneBuffer
      doneBuffer = writeBuffer
      writeBuffer = tmp
      notify()
