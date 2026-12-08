package org.rubigdata

import org.apache.hadoop.io.NullWritable
import org.apache.commons.lang3.StringUtils

import org.apache.spark.SparkConf
import org.apache.spark.sql.SparkSession
import org.apache.spark.sql.functions._
import org.apache.spark.sql.functions.lit
import org.apache.spark.sql.Dataset
import org.apache.spark.sql.DataFrame

import de.l3s.concatgz.io.warc.{WarcGzInputFormat,WarcWritable}
import de.l3s.concatgz.data.WarcRecord

import org.jsoup.Jsoup
import org.jsoup.nodes.{Document,Element}
import collection.JavaConverters._

object FJProjectOne {
  def main(args: Array[String]) {
      
    // Spark Configuration
    val sparkConf = new SparkConf()
                        .setAppName("FJProjectOne")
                        .set("spark.serializer", "org.apache.spark.serializer.KryoSerializer")
                        .registerKryoClasses(Array(classOf[WarcRecord]))
    //                  .set("spark.dynamicAllocation.enabled", "true")

    implicit val sparkSession = SparkSession.builder().config(sparkConf).getOrCreate()
    import sparkSession.implicits._ // to be able to call .toDF()
    val sc = sparkSession.sparkContext    


    // Loading warc file - is loaded correctly
    val warcfile = s"hdfs:///cc-crawl/segments/1618038056869.3/warc/CC-MAIN-20210410105831-20210410135831-0059*.warc.gz"
    val warcs = sc.newAPIHadoopFile(
                warcfile,
                classOf[WarcGzInputFormat],             // InputFormat
                classOf[NullWritable],                  // Key
                classOf[WarcWritable]                   // Value
        ).cache()

        
    // Newspaper urls of interest
    val domainsOfInterest = Seq(".sueddeutsche.de", ".zeit.de", ".faz.net", ".bild.de", ".handelsblatt.com")


    // Filtering records for websites of interest
    val broadcastDomains = sparkSession.sparkContext.broadcast(domainsOfInterest) //needs to be in the same cell, otherwise serialization error

    val records = warcs.map{ wr =>
                        try {
                            wr._2
                        } 
                        catch {
                            case e: Exception =>
                            println(s"Error in warc writable map function: ${e.getMessage}")
                            null
                        }
                    }
                    .filter{ record =>
                        try {
                            record != null && record.isValid()
                        } 
                        catch {
                            case e: Exception =>
                                println(s"Error in filter (isValid) function: ${e.getMessage}")
                                false
                        }
                    }
                    .map{ record =>
                        try {
                            record.getRecord()
                        } 
                        catch {
                            case e: Exception =>
                            println(s"Error in map (getRecord) function: ${e.getMessage}")
                            null
                        }
                    }
                    .filter{ record =>
                        try {
                            record != null && record.getHeader().getHeaderValue("WARC-Type") == "response"
                        }
                        catch {
                            case e: Exception =>
                            println(s"Error in filter (WARC-Type) function: ${e.getMessage}")
                            false
                        }
                    }
                    .filter { record =>
                        try {
                            broadcastDomains.value.exists(domain => record.getHeader().getUrl().contains(domain))
                        } 
                        catch {
                            case e: Exception =>
                            println(s"Error in filter (broadcastDomains) function: ${e.getMessage}")
                            false
                        }
                    }

    // Extract data from records and create DataFrame
    val extractedRDD = records.map{record =>
        try {
            val url = record.getHeader().getUrl() // Extract URL from the record
            if (!url.isInstanceOf[String]) {
                throw new Exception("Unexpected data type for URL: " + url.getClass)
            }
        
            val wb = record.getHttpStringBody()
            if(wb != null){
                val doc = Jsoup.parse(wb)
                val title = doc.title()
                val text = doc.body().text().toLowerCase().replaceAll("ü", "ue") // Replacement to be able to search for "Grüne"
                
                if (!doc.title().isInstanceOf[String] || !doc.body().text().isInstanceOf[String]) {
                    throw new Exception("Unexpected data type for title or text: " + title.getClass + text.getClass)
                }
                
                (url, title, text) // return
            }
            
            else{
                (url, null, null)
            }
        }
        catch{
            case e: Exception =>
            println(s"Error processing record: ${e.getMessage}")
            ("N.A.", null, null) // Return a default value or handle the error appropriately
        }
    }

    // Create a Spark DataFrame from the RDD with explicit schema
    val extractedDF = extractedRDD.toDF("url", "title", "text")
    extractedDF.createOrReplaceTempView("extractedRecords")


    // First newspaper analysis - Sueddeutsche counts
    val sueddeutscheQuery = "SELECT url, text FROM extractedRecords WHERE url LIKE '%.sueddeutsche.de%'"
    val sueddeutscheDF = sparkSession.sql(sueddeutscheQuery)
    sueddeutscheDF.createOrReplaceTempView("sueddeutscheRecords")

    // Function to count party names in a given DataFrame
    val countQuery = s"""
        SELECT 'Sueddeutsche' AS newspaper,
        COUNT(*) AS total_websites,
        SUM(CASE WHEN text LIKE '%spd%' THEN 1 ELSE null END) AS SPD_count,
        SUM(CASE WHEN text LIKE '%cdu%' THEN 1 ELSE null END) AS CDU_count,
        SUM(CASE WHEN text LIKE '%gruenen%' THEN 1 ELSE null END) AS Gruenen_count,
        SUM(CASE WHEN text LIKE '%fdp%' THEN 1 ELSE null END) AS FDP_count,
        SUM(CASE WHEN text LIKE '%afd%' THEN 1 ELSE null END) AS AfD_count,
        SUM(CASE WHEN text LIKE '%linke%' THEN 1 ELSE null END) AS Linke_count
        FROM sueddeutscheRecords
    """
    val sueddeutscheCounts = sparkSession.sql(countQuery)


    // Adding other newspapers to results

    // Define an DataFrame to hold the combined results
    var combinedDF = sueddeutscheCounts

    // Define a list of newspapers and their corresponding domain patterns
    val newspapers = List(
        ("Zeit", "%.zeit.de%"),
        ("FAZ", "%.faz.net%"),
        ("Bild", "%.bild.de%"),
        ("Handelsblatt", "%.handelsblatt.com%"),
    )

    // Iterate through each newspaper
    for ((newspaperName, domainPattern) <- newspapers) {
        // Define SQL query to filter based on newspaper domain
        val newspaperQuery = s"SELECT url, text FROM extractedRecords WHERE url LIKE '$domainPattern'"

        // Execute the query to create DataFrame for the current newspaper
        val newspaperDF = sparkSession.sql(newspaperQuery)
        newspaperDF.createOrReplaceTempView("newspaperRecords")

        // Define SQL query to count party names in the current newspaper DataFrame
        val countQuery = s"""
            SELECT '$newspaperName' AS newspaper,
            COUNT(*) AS total_websites,
            SUM(CASE WHEN text LIKE '%spd%' THEN 1 ELSE 0 END) AS SPD_count,
            SUM(CASE WHEN text LIKE '%cdu%' THEN 1 ELSE 0 END) AS CDU_count,
            SUM(CASE WHEN text LIKE '%gruenen%' THEN 1 ELSE 0 END) AS Gruenen_count,
            SUM(CASE WHEN text LIKE '%fdp%' THEN 1 ELSE 0 END) AS FDP_count,
            SUM(CASE WHEN text LIKE '%afd%' THEN 1 ELSE 0 END) AS AfD_count,
            SUM(CASE WHEN text LIKE '%linke%' THEN 1 ELSE 0 END) AS Linke_count
            FROM newspaperRecords
        """

        // Execute the count query and create DataFrame for the current newspaper
        val newspaperCounts = sparkSession.sql(countQuery)

        // Union the current newspaper counts with the combined DataFrame
        combinedDF = combinedDF.union(newspaperCounts)
    }

    // Show the combined results
    println("\n########## OUTPUT ##########")
    combinedDF.show()
    println("########### END ############\n")

    sparkSession.stop()
  }
}
