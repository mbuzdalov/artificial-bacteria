package alife.ui

import java.awt.geom.{Ellipse2D, Path2D, Rectangle2D}
import java.awt.{Color, Component, Graphics, Graphics2D, RenderingHints}
import java.awt.image.BufferedImage
import javax.swing.Icon
import scala.util.chaining.scalaUtilChainingOps

object ProceduralImages:
  inline def createProceduralImage(width: Int, height: Int)(inline painter: Graphics2D => Unit): BufferedImage =
    val img = BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB)
    val g = img.createGraphics()
    g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
    g.setRenderingHint(RenderingHints.KEY_RENDERING, RenderingHints.VALUE_RENDER_QUALITY)
    painter(g)
    g.dispose()
    img
  
  def createIcon(width: Int, height: Int)(painter: Graphics2D => Unit): Icon = new Icon:
    override def getIconWidth: Int = width
    override def getIconHeight: Int = height
    override def paintIcon(c: Component, g: Graphics, x: Int, y: Int): Unit =
      val g2 = g.create(x, y, width, height).asInstanceOf[Graphics2D]
      g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
      g2.setRenderingHint(RenderingHints.KEY_RENDERING, RenderingHints.VALUE_RENDER_QUALITY)
      painter(g2)
      g2.dispose()
  
  def drawDarkGrayBorder(g: Graphics2D, size: Int): Unit =
    g.setColor(Color.DARK_GRAY)
    g.drawRect(0, 0, size - 1, size - 1)
  
  def drawSpeaker(g: Graphics2D, size: Int, background: Color, foreground: Color): Unit =
    g.setColor(background)
    g.fillRect(0, 0, size, size)
    g.setColor(foreground)
    // magnet
    g.fill(Ellipse2D.Double(size * (0.28 - 0.15), size * (0.5 - 0.15), size * 0.3, size * 0.3))
    // outer rim
    g.fill(Ellipse2D.Double(size * (0.58 - 0.3), size * (0.5 - 0.4), size * 0.6, size * 0.8))
    // inner rim
    g.setColor(background)
    g.fill(Ellipse2D.Double(size * (0.58 - 0.27), size * (0.5 - 0.37), size * 0.54, size * 0.74))
    // magnet cover
    g.setColor(foreground)
    g.fill(Ellipse2D.Double(size * (0.55 - 0.12), size * (0.5 - 0.13), size * 0.24, size * 0.26))

  def drawRefresh(g: Graphics2D, size: Int, background: Color, foreground: Color): Unit =
    g.setColor(background)
    g.fillRect(0, 0, size, size)
    // outer circle
    g.setColor(foreground)
    g.fill(Ellipse2D.Double(size * 0.15, size * 0.15, size * 0.7, size * 0.7))
    // inner circle
    g.setColor(background)
    g.fill(Ellipse2D.Double(size * 0.3, size * 0.3, size * 0.4, size * 0.4))
    // circle cutout
    g.fill(Path2D.Double()
      .tap(_.moveTo(size * 0.5, size * 0.5))
      .tap(_.lineTo(size, 0.0))
      .tap(_.lineTo(size, size))
      .tap(_.closePath()))
    // arrow
    g.setColor(foreground)
    g.fill(Path2D.Double()
      .tap(_.moveTo(size * 0.55, size * 0.45))
      .tap(_.lineTo(size * 0.85, size * 0.15))
      .tap(_.lineTo(size * 0.85, size * 0.45))
      .tap(_.closePath()))

  def drawPause(g: Graphics2D, size: Int, background: Color, foreground: Color): Unit =
    g.setColor(background)
    g.fillRect(0, 0, size, size)
    g.setColor(foreground)
    g.fill(Rectangle2D.Double(size * 0.2, size * 0.2, size * 0.2, size * 0.6))
    g.fill(Rectangle2D.Double(size * 0.6, size * 0.2, size * 0.2, size * 0.6))
    
  def drawPlay(g: Graphics2D, size: Int, background: Color, foreground: Color): Unit =
    g.setColor(background)
    g.fillRect(0, 0, size, size)
    g.setColor(foreground)
    g.fill(Path2D.Double()
      .tap(_.moveTo(size * 0.25, size * 0.2))
      .tap(_.lineTo(size * 0.85, size * 0.5))
      .tap(_.lineTo(size * 0.25, size * 0.8))
      .tap(_.closePath()))
  
  def drawStop(g: Graphics2D, size: Int, background: Color, mainColor: Color, middleColor: Color): Unit =
    g.setColor(background)
    g.fillRect(0, 0, size, size)
    // red circle
    g.setColor(mainColor)
    g.fill(Ellipse2D.Double(0.1 * size, 0.1 * size, 0.8 * size, 0.8 * size))
    // white stripe
    g.setColor(middleColor)
    g.fill(Rectangle2D.Double(0.25 * size, 0.42 * size, 0.5 * size, 0.16 * size))
