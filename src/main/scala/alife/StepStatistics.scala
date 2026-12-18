package alife

import alife.util.Loops.loopFromUntil

case class StepStatistics(iteration: Long,
                          maxGenomeSize: Int, averageGenomeSize: Double, numberOfBacteria: Int,
                          averageHealth: Double, maximalHealth: Double, totalFood: Double, maxFood: Double,
                          actionCounts: IArray[Int],
                          maxLife: Int, maxChildren: Int, maxTravelDistance: Int, maxSpeed: Double, nMonsters: Int,
                          avgNecessaryInstructions: Double, avgNecessaryInstructionRatio: Double)

object StepStatistics:
  def computeFrom(simulation: Simulation): StepStatistics =
    var maxHealth = 0.0
    var sumHealths = 0.0
    var totalFood = 0.0
    var maxFood = 0.0
    var maxGenomeSize = 0
    var sumGenomeSizes = 0L
    var nMonsters = 0
    
    var maxLifeSpan = 0
    var maxChildren = 0
    var maxDistance = 0
    var maxSpeed = 0.0
    
    var sumNecessaryInstructions = 0
    var sumNecessaryInstructionRates = 0.0
    
    var nAliveBacteria = 0
    val field = simulation.field
    
    loopFromUntil(0, field.height): y =>
      loopFromUntil(0, field.width): x =>
        val cell = field.getSquare(x, y)
        totalFood += cell.food
        maxFood = math.max(maxFood, cell.food)
        val ind = cell.individual
        if ind != null then
          nAliveBacteria += 1
          sumHealths += ind.health
          maxHealth = math.max(maxHealth, ind.health)
          if ind.label < 0 then nMonsters += 1
          maxGenomeSize = math.max(maxGenomeSize, ind.genome.size)
          sumGenomeSizes += ind.genome.size
          maxLifeSpan = math.max(maxLifeSpan, ind.lifeSpan)
          maxChildren = math.max(maxChildren, ind.numberOfChildren)
          maxDistance = math.max(maxDistance, ind.travelDistance)
          maxSpeed = math.max(maxSpeed, ind.averageSpeed)
          val necessaryInstructions = ind.necessaryInstructions(simulation.config)
          sumNecessaryInstructions += necessaryInstructions
          sumNecessaryInstructionRates += necessaryInstructions.toDouble / ind.genome.size
    
    val actionCount = Array.ofDim[Int](simulation.config.actions.size)
    simulation.fillLastActionCount(actionCount)
    
    StepStatistics(
      iteration = simulation.iterationsPerformed,
      maxGenomeSize = maxGenomeSize,
      averageGenomeSize = sumGenomeSizes.toDouble / nAliveBacteria,
      numberOfBacteria = nAliveBacteria,
      averageHealth = sumHealths / nAliveBacteria,
      maximalHealth = maxHealth,
      totalFood = totalFood,
      maxFood = maxFood,
      actionCounts = IArray.unsafeFromArray(actionCount),
      maxLife = maxLifeSpan,
      maxChildren = maxChildren,
      maxTravelDistance = maxDistance,
      maxSpeed = maxSpeed,
      nMonsters = nMonsters,
      avgNecessaryInstructions = sumNecessaryInstructions.toDouble / nAliveBacteria,
      avgNecessaryInstructionRatio = sumNecessaryInstructionRates / nAliveBacteria,
    )
