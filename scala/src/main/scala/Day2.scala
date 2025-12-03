import common.InputSyntax.InputSyntax
import common.{Interval, MainBase}

abstract class Day2Base extends MainBase(2) {}

private object Day2Problem1 extends Day2Base {
  def parseInput(value: List[String]): List[(Long, Long)] =
    value.head.split(",").toList.map { range =>
      val rangeValues = range.split("-")
      (rangeValues.head.toLong, rangeValues.last.toLong)
    }

  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val kept = input.flatMap{
      v => Range.inclusive(0, (v._2 - v._1).toInt).map(v2 => (v._1, v2))
    }.flatMap {
      case (root, increment) =>
        val value = root + increment
        val numDigits = math.log10(value).toInt + 1
        val mask = Range(0, numDigits/2).fold(1)((a, _) => a * 10)
        if(numDigits %2 == 0) {
          if(value / mask == (value % mask)) {
            Some(value)
          } else {
            None
          }
        } else {
          None
        }
    }

    kept.sum.toString
  }
}

private object Day2Problem2 extends Day2Base {
  def parseInput(value: List[String]): List[(Long, Long)] =
    value.head.split(",").toList.map { range =>
      val rangeValues = range.split("-")
      (rangeValues.head.toLong, rangeValues.last.toLong)
    }

  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val kept = input.flatMap{
      v => Range.inclusive(0, (v._2 - v._1).toInt).map(v2 => (v._1, v2))
    }.flatMap {
      case (root, increment) =>
        val value = root + increment
        val valueStr = value.toString
        val remaining = Range.inclusive(1, valueStr.length / 2).toList.flatMap {
          chunkLength =>
            if (valueStr.length % chunkLength == 0) {
              val repeatedStr = valueStr.take(chunkLength) * (valueStr.length / chunkLength)
              if(repeatedStr == valueStr) {
                Some(valueStr)
              } else {
                None
              }
            } else {
              None
            }
        }
        if(remaining.isEmpty) {
          None
        } else {
          Some(value)
        }
    }

    kept.sum.toString
  }
}