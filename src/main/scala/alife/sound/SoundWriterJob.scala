package alife.sound

import alife.Field
import alife.util.Loops.*

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import javax.sound.sampled.{AudioFormat, AudioSystem, LineUnavailableException, SourceDataLine}
import scala.compiletime.uninitialized

/**
 * This takes a field being tracked and a `SoundSynthesizer` and produces sound
 * via Java's `AudioSystem`. The sound is produced in the 16-bit stereo format.
 * @param synthesizer the synthesizer to produce frames.
 * @param initialConfig the initial configuration to use: enabled or disabled, frequency, buffer size; see `SoundWriterJob.Config`.
 */
class SoundWriterJob(synthesizer: SoundSynthesizer, initialConfig: SoundWriterJob.Config) extends Runnable, AutoCloseable:
  private val incomingConfig = AtomicReference[SoundWriterJob.Config](null)
  private val field = AtomicReference[Field](null)
  private val failMessage = AtomicReference[String](null)
  private val waitMonitor = new AnyRef
  private var config: SoundWriterJob.Config = uninitialized
  private val isActive = AtomicBoolean(true)

  def setField(newField: Field): Unit = field.set(newField)
  def clearField(): Unit = field.set(null)
  
  def hasError: Boolean = failMessage.get() == null
  def errorMessage: String = failMessage.get()
  
  def getConfig: SoundWriterJob.Config = config
  def setConfig(newConfig: SoundWriterJob.Config): Unit =
    incomingConfig.set(newConfig)
    waitMonitor.synchronized:
      waitMonitor.notify()
  
  override def close(): Unit =
    isActive.set(false)
    waitMonitor.synchronized:
      waitMonitor.notify()
  
  override def run(): Unit =
    val fieldSideBuffer = Array.ofDim[Double](2)
    var normalizationAmplitude = 1.0
    var buffer: Array[Byte] = null
    var dataLine: SourceDataLine = null
    var nFrames = 0L

    incomingConfig.set(initialConfig)

    while isActive.get() do
      if dataLine != null && incomingConfig.get() == null then
        // if the data line is alive and no changes are incoming, then just do the processing
        val f = field.get()
        if f == null
        then java.util.Arrays.fill(buffer, 0.toByte)
        else loopFromUntil(0, config.bufferSize): i =>
          synthesizer.synthesizeOneFrame(f, nFrames.toDouble / config.frequency, fieldSideBuffer)
          nFrames += 1
          val maxFieldValue = math.max(math.abs(fieldSideBuffer(0)), math.abs(fieldSideBuffer(1)))
          normalizationAmplitude = math.max(1, math.max(normalizationAmplitude / 1.00001, maxFieldValue))
          val leftValue = (fieldSideBuffer(0) / normalizationAmplitude * 32767).toInt
          val rightValue = (fieldSideBuffer(1) / normalizationAmplitude * 32767).toInt
          val off = i * 4
          buffer(off) = (leftValue & 0xff).toByte
          buffer(off + 1) = (leftValue >> 8).toByte
          buffer(off + 2) = (rightValue & 0xff).toByte
          buffer(off + 3) = (rightValue >> 8).toByte
        dataLine.write(buffer, 0, buffer.length)
      else
        if dataLine != null then
          // stop and destroy the existing data line
          // we can only get there if we have detected changes, so we continue with getting and applying them immediately
          config = incomingConfig.getAndSet(null)
          assert(config != null)
          dataLine.stop()
          dataLine.close()
          dataLine = null
          buffer = null
        else
          // wait for changes
          waitMonitor.synchronized:
            var newConfig: SoundWriterJob.Config = null
            while
              newConfig = incomingConfig.getAndSet(null)
              isActive.get() && newConfig == null
            do waitMonitor.wait()
            config = newConfig
        end if
        if isActive.get() then
          // reset error messages and counters
          failMessage.set(null)
          nFrames = 0
          if config.enabled then
            // try to create a new data line
            val audioFormat = AudioFormat(config.frequency, 16, 2, true, false)
            try
              dataLine = AudioSystem.getSourceDataLine(audioFormat)
              dataLine.open(audioFormat)
              dataLine.start()
              buffer = Array.ofDim(4 * config.bufferSize)
            catch
              case e: LineUnavailableException =>
                dataLine = null
                failMessage.set(s"LineUnavailableException: ${e.getMessage}")
          end if
        end if
      end if
    end while
  end run

object SoundWriterJob:
  case class Config(enabled: Boolean, frequency: Float, bufferSize: Int):
    require(bufferSize > 0)
  