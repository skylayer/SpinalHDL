package spinal.sim

import org.apache.commons.io.FileUtils
import spinal.sim.vpi.SharedMemIface

import java.io.{BufferedInputStream, File, FileInputStream, PrintWriter}
import java.nio.file.{Files, Paths}
import java.security.MessageDigest
import scala.sys.process.{Process, ProcessLogger}

import scala.collection.mutable
import scala.collection.JavaConverters._

/** Thread-safe cache locks for VCS compilation caching */
object VCSBackend {
  val cacheGlobalLock = new Object()
  val cachePathLockMap = mutable.HashMap[String, Object]()
}

case class VCSFlags(
                     vloganFlags    : mutable.ArrayBuffer[String],
                     vhdlFlags    : mutable.ArrayBuffer[String],
                     elaborateFlags    : mutable.ArrayBuffer[String],
                     runFlags    : mutable.ArrayBuffer[String]
                   ) {
  private def addFlags(container: mutable.ArrayBuffer[String], flags: String*): this.type = {
    flags.foreach {f=>
      container ++= f.split(" ")
    }
    this
  }

  def withDefaultVloganFlags(): this.type = {
    vloganFlags ++= List(
      "-nc",
      "-full64",
      "-sverilog",
      "+v2k",
      "-ntb",
      "-debug_access+all",
      "-l vlogan.log"
    )
    this
  }
  def withVloganFlags(flags: String*): this.type = addFlags(vloganFlags, flags:_*)

  def getVloganFlags: String = vloganFlags.mkString(" ")

  def withDefaultVhdlanFlags(): this.type = {
    vhdlFlags ++= List(
      "-nc",
      "-full64",
      "-debug_access+all",
      "-l vhdlan.log"
    )
    this
  }
  def withVhdlFlags(flags: String*): this.type = addFlags(vhdlFlags, flags:_*)
  def getVhdlFlags : String = vhdlFlags.mkString(" ")

  def withAnalysisFlags(flags: String*): this.type = {
    withVloganFlags(flags:_*)
    withVhdlFlags(flags:_*)
  }

  def withDefaultElabFlags(): this.type = {
    elaborateFlags ++= List(
      "-full64",
      "-quiet",
      "-debug_access+all",
      "-debug_acc+pp+dmptf",
      "-debug_region=+cell+encrypt",
      "-l vcs.log",
      "+vpi",
      "+vcs+initreg+random"
    )
    this
  }
  def withElabFlags(flags: String*): this.type = addFlags(elaborateFlags, flags:_*)
  def getElabFlags: String = elaborateFlags.mkString(" ")

  def withDefaultRunFlags(): this.type = {
    this
  }

  def withRunFlags(flags: String*): this.type = addFlags(runFlags, flags:_*)
  def getRunFlags: String = runFlags.mkString(" ")

  def withDefaultFlags(): this.type = {
    withDefaultVloganFlags()
    withDefaultVhdlanFlags()
    withDefaultElabFlags()
    withDefaultRunFlags()
    this
  }
}

object VCSFlags {
  def default: VCSFlags = VCSFlags(
    mutable.ArrayBuffer[String](),
    mutable.ArrayBuffer[String](),
    mutable.ArrayBuffer[String](),
    mutable.ArrayBuffer[String]()
  ).withDefaultFlags()

  /**
    * Back compatibility for old API
    * @param compileFlags - analysis flags used for both vlogan and vhdlan
    * @param elaborateFlags - vcs elaboration flags
    * @param runFlags - simv run flags
    * @return
    */
  def apply(
             compileFlags: List[String] = List[String](),
             elaborateFlags: List[String] = List[String](),
             runFlags: List[String] = List[String]()
           ) : VCSFlags = {
    VCSFlags.default.withAnalysisFlags(compileFlags:_*).withElabFlags(elaborateFlags:_*).withRunFlags(runFlags:_*)
  }
}

class VCSBackendConfig extends VpiBackendConfig {
  var flags: VCSFlags = null
  var vcsCC: Option[String] = None
  var vcsLd: Option[String] = None
  var waveDepth = 0
  var simSetupFile: String = _
  var envSetup: ()=> Unit = _
  
  // Xilinx IP support
  var xilinxDevice: String = "xc7vx485tffg1157-1"
  var ipTclSourcesPaths: mutable.ArrayBuffer[String] = mutable.ArrayBuffer[String]()
  var vivadoHome: Option[String] = sys.env.get("VIVADO_HOME")
  var enableXilinxIpExport: Boolean = false  // Must be explicitly enabled
  var vcsCompiledLibsPath: Option[String] = None
  
  // VCS compilation cache configuration
  // Note: useCache is inherited from VpiBackendConfig (default false)
  // Set useCache = true to enable VCS compilation caching
  var maxCacheEntries: Int = 100
  var vcsCachePath: String = "./simWorkspace/.vcsCache"
}

class VCSBackend(config: VCSBackendConfig) extends VpiBackend(config) {
  override def isBufferedWrite: Boolean = true

  val availableFormats = Array(WaveFormat.VCD, WaveFormat.VPD, WaveFormat.DEFAULT, WaveFormat.FSDB, WaveFormat.NONE)

  val format = if (availableFormats contains config.waveFormat) {
    config.waveFormat
  } else {
    println("Wave format " + config.waveFormat + " not supported by VCS for now")
    WaveFormat.NONE
  }
  val fullWaveName = Some(config.wavePrefix).map(_ + "_").getOrElse("") + toplevelName

  // VCS compilation cache configuration
  private val cacheEnabled = config.useCache
  private val cachePath = config.vcsCachePath
  private val maxCacheEntries = config.maxCacheEntries
  private var workspaceCacheDir: File = null
  private var hashCacheDir: File = null

  val vpiModuleName = "vpi_vcs.so"
  val vpiModulePath = pluginsPath + "/" + vpiModuleName
  val vpiModuleAbsPath = new File(vpiModulePath).getAbsolutePath.mkString
  val vpiInclude = sys.env.get("VCS_HOME") match {
    case Some(x) => x + "/include"
    case None => {
//      println("VCS_HOME not found")
      assert(assertion = false, "VCS_HOME not found! Setup your synopsys environment first.")
      ""
    }
  }

  val verdi_home = sys.env.get("VERDI_HOME") match {
    case Some(x) => x
    case None => {
      if (config.waveFormat == WaveFormat.FSDB) {
        var info = "$VERDI_HOME not found"
        if (!sys.env.contains("LD_LIBRARY_PATH")) {
          info += "\n $LD_LIBRARY_PATH not found"
        }
        println(s"[Error]: ${info}")
        " "
      }
    }
  }

  val timeScale = config.timePrecision match {
    case null => "1ns/1ns"
    case t => "1ns/" + t.replace(" ", "")
  }

  // Cache synchronization methods (thread-safe access to shared cache)
  private def cacheGlobalSynchronized[T](function: => T): T = {
    if (cacheEnabled) {
      VCSBackend.cacheGlobalLock.synchronized { function }
    } else {
      function
    }
  }

  private def cacheSynchronized[T](cacheFile: File)(function: => T): T = {
    if (cacheEnabled && cacheFile != null) {
      var lock: Object = null
      VCSBackend.cachePathLockMap.synchronized {
        lock = VCSBackend.cachePathLockMap.getOrElseUpdate(
          cacheFile.getCanonicalPath, new Object()
        )
      }
      lock.synchronized { function }
    } else {
      function
    }
  }

  /** Calculate SHA-1 hash of all inputs that affect VCS compilation */
  private def calculateCacheHash(): String = {
    val md = MessageDigest.getInstance("SHA-1")

    def hashBytes(data: Array[Byte]): Unit = {
      md.update(data)
      md.update(0.toByte) // Separator
    }

    def hashString(s: String): Unit = hashBytes(s.getBytes("UTF-8"))

    def hashFile(file: File): Unit = {
      if (file.exists() && file.isFile) {
        val bis = new BufferedInputStream(new FileInputStream(file))
        try {
          val buf = new Array[Byte](8192)
          Iterator.continually(bis.read(buf)).takeWhile(_ >= 0).foreach { len =>
            md.update(buf, 0, len)
          }
        } finally {
          bis.close()
        }
        md.update(0.toByte)
      }
    }

    // Cache path (affects file locations)
    hashString(cachePath)

    // VCS version
    try {
      val vcsVersionOut = new StringBuilder
      Process(Seq("vcs", "-ID")).lineStream.foreach(line => vcsVersionOut.append(line))
      hashString(vcsVersionOut.toString)
    } catch {
      case _: Exception => hashString("vcs-version-unknown")
    }

    // RTL source files (includes elaboration results)
    config.rtlSourcesPaths.sorted.foreach(p => hashFile(new File(p)))

    // Include directories
    config.rtlIncludeDirs.sorted.foreach { dir =>
      val dirFile = new File(dir)
      if (dirFile.isDirectory) {
        FileUtils.listFiles(dirFile, null, true).asScala.toSeq
          .sortBy(_.getAbsolutePath).foreach(f => hashFile(f))
      }
    }

    // Xilinx IP TCL files
    config.ipTclSourcesPaths.sorted.foreach(p => hashFile(new File(p)))

    // VCS flags
    hashString(vloganFlags())
    hashString(vhdlanFlags())
    hashString(vcsFlags())

    // Configuration
    hashString(config.xilinxDevice)
    hashString(config.vcsCompiledLibsPath.getOrElse(""))
    hashString(config.enableXilinxIpExport.toString)
    if (config.timePrecision != null)
      hashString(config.timePrecision.toString)
    hashString(format.toString)
    hashString(config.waveDepth.toString)

    // Generate hash string
    md.digest().map(b => f"${b & 0xFF}%02x").mkString
  }

  /** Manage cache entries - remove old entries when limit is reached (LRU) */
  private def manageCacheEntries(): Unit = {
    cacheGlobalSynchronized {
      val cacheDir = new File(cachePath)
      if (cacheDir.isDirectory && maxCacheEntries > 0) {
        val entries = cacheDir.listFiles()
          .filter(_.isDirectory)
          .sortBy(_.lastModified())
          .toBuffer

        val currentExists = hashCacheDir != null && hashCacheDir.isDirectory
        val maxAllowed = if (currentExists) maxCacheEntries else maxCacheEntries - 1

        while (entries.length > maxAllowed) {
          val oldest = entries.head
          if (hashCacheDir == null ||
            oldest.getCanonicalPath != hashCacheDir.getCanonicalPath) {
            cacheSynchronized(oldest) {
              FileUtils.deleteQuietly(oldest)
            }
          }
          entries.remove(0)
        }
      }
    }
  }

  /** Save compiled VCS artifacts to cache */
  private def saveToCache(): Unit = {
    if (!cacheEnabled || workspaceCacheDir == null) return

    FileUtils.deleteQuietly(workspaceCacheDir)
    workspaceCacheDir.mkdirs()

    val workDir = new File(workspacePath)

    // Copy essential files
    val simvFile = new File(workDir, toplevelName)
    if (simvFile.exists()) {
      FileUtils.copyFile(simvFile, new File(workspaceCacheDir, toplevelName))
    }

    val csrcDir = new File(workDir, "csrc")
    if (csrcDir.isDirectory) {
      FileUtils.copyDirectory(csrcDir, new File(workspaceCacheDir, "csrc"))
    }

    val simSetup = new File(workDir, "synopsys_sim.setup")
    if (simSetup.exists()) {
      FileUtils.copyFile(simSetup, new File(workspaceCacheDir, "synopsys_sim.setup"))
    }

    val xilinxIps = new File(workDir, "xilinx_ips")
    if (xilinxIps.isDirectory) {
      FileUtils.copyDirectory(xilinxIps, new File(workspaceCacheDir, "xilinx_ips"))
    }

    // Copy .daidir directory (VCS debug info)
    val daidirDir = new File(workDir, toplevelName + ".daidir")
    if (daidirDir.isDirectory) {
      FileUtils.copyDirectory(daidirDir, new File(workspaceCacheDir, toplevelName + ".daidir"))
    }

    // Update access time for LRU
    if (hashCacheDir != null) {
      FileUtils.touch(hashCacheDir)
    }

    println(s"[info] Saved VCS compilation to cache: ${workspaceCacheDir.getAbsolutePath}")
  }

  /** Restore compiled VCS artifacts from cache */
  private def restoreFromCache(): Unit = {
    if (!cacheEnabled || workspaceCacheDir == null) return

    val workDir = new File(workspacePath)
    FileUtils.deleteQuietly(workDir)
    workDir.mkdirs()

    // Restore from cache
    FileUtils.copyDirectory(workspaceCacheDir, workDir)

    // Update access time for LRU
    if (hashCacheDir != null) {
      FileUtils.touch(hashCacheDir)
    }
  }


  def compileVPI(): Unit = {
    if (Files.exists(Paths.get(vpiModulePath))) {
      return
    }
    val vpiPluginSource = Array("/VpiPlugin.cpp", "/SharedStruct.hpp")
    for (filename <- vpiPluginSource) {
      val cppSourceFile = new PrintWriter(new File(pluginsPath + "/" + filename))
      val stream = getClass.getResourceAsStream(filename)
      cppSourceFile.write(scala.io.Source.fromInputStream(stream).mkString)
      cppSourceFile.close()
    }
    val vpiCFlags = s"-DVCS_PLUGIN -I$vpiInclude -fPIC -shared"
    val vpiCommand = Seq(
      CC,
      CFLAGS,
      vpiCFlags,
      "VpiPlugin.cpp",
      "-o",
      vpiModuleName
    ).mkString(" ")
    println(s"[VPI] $vpiCommand")
    doCmd(
      vpiCommand,
      new File(pluginsPath),
      s"Compilation of $vpiModuleName failed"
    )
  }

  private def vloganFlags(): String = config.flags.getVloganFlags

  private def vhdlanFlags(): String = config.flags.getVhdlFlags

  private def vcsFlags(): String = {
    val vpiFlags = List(
      "-load", s"$vpiModuleAbsPath:entry_point_cb"
    )
    val topFlags = List(
      "-o", toplevelName
    )
    val commonFlags = config.flags.elaborateFlags.toList ++ vpiFlags ++ topFlags :+ s"-timescale=$timeScale"
    val cc = config.vcsCC match {
      case Some(x) => List("-cc", x)
      case None    => List.empty
    }
    val ld = config.vcsLd match {
      case Some(x) => List("-ld", x)
      case None    => List.empty
    }

    val dump = waveFormat match {
      case WaveFormat.VCD => List(s"+vcs+dumpvars+$fullWaveName.vcd")
      case WaveFormat.VPD => List(s"+vcs+vcdpluson")
      case WaveFormat.FSDB =>
        List(s"-P ${verdi_home}/share/PLI/VCS/LINUX64/novas.tab", s"$verdi_home/share/PLI/VCS/LINUX64/pli.a")
      case _ => List.empty
    }
    
    // Note: Xilinx IP simulation library paths are NOT added here because:
    // 1. IPs are compiled separately by exportXilinxIps() with proper library setup
    // 2. These -y and +incdir+ options are vlogan options, not vcs options
    // 3. Adding them to vcs causes "Illegal use of parse only options" error
    
    val cmd = (commonFlags ++ cc ++ ld ++ dump).mkString(" ")
    cmd
  }

  def setupEnvironment(): Unit = {
    if (config.simSetupFile != null) {
      val simSetupFile = new File(config.simSetupFile)
      FileUtils.copyFileToDirectory(simSetupFile, new File(workspacePath))
    }
    if (config.envSetup != null) {
      config.envSetup()
    }
  }

  /**
    * Export Xilinx IPs for VCS simulation using Vivado's export_simulation command.
    * This method runs the generated compile scripts which handle library dependencies.
    * Returns the list of top-level Verilog wrappers to add to main compilation.
    */
  def exportXilinxIps(): Seq[String] = {
    if (!config.enableXilinxIpExport || config.ipTclSourcesPaths.isEmpty) {
      return Seq.empty
    }
    
    val vivadoPath = config.vivadoHome match {
      case Some(vh) => vh + "/bin/vivado"
      case None =>
        println("[WARNING] VIVADO_HOME not set. Skipping Xilinx IP export for VCS.")
        return Seq.empty
    }
    
    // Use absolute paths throughout to avoid issues when running Vivado from a subdirectory
    val absWorkspacePath = new File(workspacePath).getAbsolutePath
    val projectName = toplevelName + "_vcs_ips"
    val exportDir = s"$absWorkspacePath/xilinx_ips"
    val ipUserFilesDir = s"$absWorkspacePath/$projectName.ip_user_files"
    val ipStaticDir = s"$ipUserFilesDir/ipstatic"
    
    // Build export_simulation command based on whether pre-compiled libs are available
    val exportSimCmd = config.vcsCompiledLibsPath match {
      case Some(libPath) =>
        // With pre-compiled libraries (faster compile)
        s"""export_simulation \\
          |-simulator vcs \\
          |-of_objects [get_ips] \\
          |-directory $exportDir \\
          |-ip_user_files_dir $ipUserFilesDir \\
          |-ipstatic_source_dir $ipStaticDir \\
          |-lib_map_path $libPath \\
          |-use_ip_compiled_libs \\
          |-export_source_files \\
          |-force""".stripMargin
      case None =>
        // Without pre-compiled libraries (compiles IP static locally)
        s"""export_simulation \\
          |-simulator vcs \\
          |-of_objects [get_ips] \\
          |-directory $exportDir \\
          |-ip_user_files_dir $ipUserFilesDir \\
          |-ipstatic_source_dir $ipStaticDir \\
          |-export_source_files \\
          |-force""".stripMargin
    }
    
    val tclScript = s"""# Auto-generated by SpinalHDL VCS Backend
      |# Based on Vivado UG835 export_simulation documentation
      |
      |create_project -force $projectName $absWorkspacePath -part ${config.xilinxDevice}
      |
      |# Source all IP TCL scripts (creates IPs)
      |${config.ipTclSourcesPaths.map(p => s"source $p").mkString("\n")}
      |
      |# Generate simulation output products for all IPs
      |generate_target simulation [get_ips]
      |
      |# Export simulation scripts and sources for VCS
      |$exportSimCmd
      |
      |close_project
      |exit
      |""".stripMargin
    
    val tclFilePath = s"$absWorkspacePath/export_ips.tcl"
    val logFilePath = s"$absWorkspacePath/vivado_export.log"
    
    val tclFile = new PrintWriter(new File(tclFilePath))
    tclFile.write(tclScript)
    tclFile.close()
    
    // Run Vivado in batch mode with absolute paths
    val vivadoCmd = s"$vivadoPath -mode batch -source $tclFilePath -log $logFilePath"
    println(s"[VIVADO] Exporting Xilinx IPs for VCS simulation...")
    doCmd(vivadoCmd, new File(absWorkspacePath), "Vivado IP export failed")
    
    // Find and execute generated VCS compile scripts for each IP
    // This properly compiles VHDL to separate libraries in dependency order
    val xilinxIpsDir = new File(exportDir)
    val ipDirs = if (xilinxIpsDir.exists()) xilinxIpsDir.listFiles().filter(_.isDirectory) else Array.empty[File]
    
    val topVerilogWrappers = scala.collection.mutable.ArrayBuffer[String]()
    
    for (ipDir <- ipDirs) {
      val vcsDir = new File(ipDir, "vcs")
      val compileScript = vcsDir.listFiles().find(_.getName.endsWith(".sh"))
      
      compileScript.foreach { script =>
        val ipName = script.getName.stripSuffix(".sh")
        println(s"[VCS] Compiling Xilinx IP: $ipName")
        
        // Read original script
        val origContent = scala.io.Source.fromFile(script).mkString
        
        // Extract design_libs array from original script
        val designLibsMatch = """design_libs=\((.*?)\)""".r.findFirstMatchIn(origContent)
        val designLibs = designLibsMatch.map(_.group(1)).getOrElse(
          "xbip_utils_v3_0_10 axi_utils_v2_0_6 xbip_pipe_v3_0_6 xbip_dsp48_wrapper_v3_0_4 xbip_dsp48_addsub_v3_0_6 xbip_dsp48_multadd_v3_0_6 xbip_bram18k_v3_0_6 mult_gen_v12_0_17 floating_point_v7_1_12 xil_defaultlib"
        )
        
        // Extract compile() function body by looking for patterns 
        val compileStartPattern = """(?s)compile\(\)\s*\{""".r
        val compileEndPattern = """(?s)\}\s*\n\s*#\s*RUN_STEP:\s*<elaborate>""".r
        
        val startMatch = compileStartPattern.findFirstMatchIn(origContent)
        val compileBody = startMatch.map { m =>
          val afterStart = origContent.substring(m.end)
          val endMatch = compileEndPattern.findFirstMatchIn(afterStart)
          endMatch.map { e =>
            afterStart.substring(0, e.start).trim
          }.getOrElse("")
        }.getOrElse("")
        
        if (compileBody.isEmpty) {
          println(s"[WARNING] Could not extract compile function from $script")
        }
        
        // If pre-compiled libraries are available, add OTHERS reference
        val othersLine = config.vcsCompiledLibsPath.map { libPath =>
          s"OTHERS=$libPath/synopsys_sim.setup"
        }.getOrElse("")
        
        // Create standalone compile script with inline variables and compile body
        val compileOnlyScript = s"""#!/bin/bash -f
          |# Auto-generated by SpinalHDL VCS Backend
          |set -e  # Exit on error
          |
          |ref_dir="srcs"
          |vlogan_opts="-full64"
          |vhdlan_opts="-full64"  
          |sim_lib_dir="vcs_lib"
          |design_libs=($designLibs)
          |
          |# Create synopsys_sim.setup
          |file="synopsys_sim.setup"
          |rm -f $$file
          |touch $$file
          |for lib in $${design_libs[@]}; do
          |  echo "$$lib:$$sim_lib_dir/$$lib" >> $$file
          |done
          |${if (othersLine.nonEmpty) s"""echo "$othersLine" >> $$file""" else ""}
          |
          |# Create library directories
          |for lib in $${design_libs[@]}; do
          |  mkdir -p $$sim_lib_dir/$$lib
          |done
          |
          |# Run compile commands
          |$compileBody
          |
          |echo "[VCS] IP compilation completed: $ipName"
          |""".stripMargin
        
        val wrapperPath = new File(vcsDir, "compile_only.sh")
        val wrapperWriter = new PrintWriter(wrapperPath)
        wrapperWriter.write(compileOnlyScript)
        wrapperWriter.close()
        
        val compileCmd = s"bash ${wrapperPath.getAbsolutePath}"
        
        // Run compilation from vcs directory 
        println(s"[VCS] Running IP compile script...")
        doCmd(compileCmd, vcsDir, s"Xilinx IP compilation failed for $ipName")
        
        // Copy synopsys_sim.setup and vcs_lib to workspace for main VCS elaboration
        val ipSimSetup = new File(vcsDir, "synopsys_sim.setup")
        val ipVcsLib = new File(vcsDir, "vcs_lib")
        
        if (ipVcsLib.exists()) {
          // Merge vcs_lib libraries into workspace
          val wsVcsLib = new File(absWorkspacePath, "vcs_lib")
          if (!wsVcsLib.exists()) wsVcsLib.mkdir()
          
          ipVcsLib.listFiles().filter(_.isDirectory).foreach { libDir =>
            val targetLibDir = new File(wsVcsLib, libDir.getName)
            if (!targetLibDir.exists()) {
              FileUtils.copyDirectory(libDir, targetLibDir)
            }
          }
          
          // Merge synopsys_sim.setup entries
          if (ipSimSetup.exists()) {
            mergeSimSetup(ipSimSetup, new File(absWorkspacePath, "synopsys_sim.setup"))
          }
        }
        
        // Find top-level Verilog wrapper (xil_defaultlib/<ipName>.v)
        val wrapperDir = new File(vcsDir, s"srcs/ip/$ipName/xil_defaultlib")
        if (wrapperDir.exists()) {
          wrapperDir.listFiles().filter(_.getName.endsWith(".v")).foreach { vFile =>
            topVerilogWrappers += vFile.getAbsolutePath
          }
        }
        
        // Also include glbl.v if present
        val glblFile = new File(vcsDir, "glbl.v")
        if (glblFile.exists()) {
          topVerilogWrappers += glblFile.getAbsolutePath
        }
      }
    }
    
    if (topVerilogWrappers.nonEmpty) {
      println(s"[VIVADO] Compiled ${ipDirs.length} Xilinx IPs, ${topVerilogWrappers.size} Verilog wrappers")
    }
    
    topVerilogWrappers.toSeq
  }
  
  /** Merge IP simulation setup file into workspace setup file, preserving OTHERS references */
  private def mergeSimSetup(src: File, dst: File): Unit = {
    val srcLines = scala.io.Source.fromFile(src).getLines().toSeq
    val dstLines = if (dst.exists()) scala.io.Source.fromFile(dst).getLines().toSet else Set.empty[String]
    
    // Keep library mappings, and also keep OTHERS= line (it points to pre-compiled libs)
    val newLibEntries = srcLines.filterNot(line => 
      dstLines.contains(line) || line.trim.isEmpty
    )
    
    if (newLibEntries.nonEmpty) {
      val writer = new java.io.FileWriter(dst, true) // append mode
      newLibEntries.foreach(line => writer.write(line + "\n"))
      writer.close()
    }
  }

  def analyzeRTL(): Unit = {
    // Setup cache directories if caching is enabled
    if (cacheEnabled) {
      val hash = calculateCacheHash()
      hashCacheDir = new File(s"$cachePath/$hash")
      workspaceCacheDir = new File(s"$cachePath/$hash/$workspaceName")
      manageCacheEntries()
    }

    val workDir = if (hashCacheDir != null) hashCacheDir else new File(workspacePath)

    cacheSynchronized(workDir) {
      // Check cache validity
      var useCompiledCache = false
      if (cacheEnabled && workspaceCacheDir != null && workspaceCacheDir.isDirectory) {
        val simvExists = new File(workspaceCacheDir, toplevelName).exists()
        val csrcExists = new File(workspaceCacheDir, "csrc").isDirectory

        if (simvExists && csrcExists) {
          println("[info] Found cached VCS binaries")
          useCompiledCache = true
        }
      }

      if (useCompiledCache) {
        // Cache HIT - restore from cache
        restoreFromCache()
        println(f"[Progress] VCS compilation skipped (using cache)")
      } else {
        // Cache MISS - full compilation
        doFullCompilation()
        
        // Save to cache
        if (cacheEnabled) {
          saveToCache()
        }
      }
    }
  }

  /** Perform full VCS compilation (analyze + elaborate) */
  private def doFullCompilation(): Unit = {
    // Export Xilinx IPs if present
    val xilinxIpSources = exportXilinxIps()
    
    val verilogSourcePaths = rtlSourcesPaths.filter { s =>
      s.endsWith(".v") || s.endsWith(".sv") || s.endsWith(".vl") || s.endsWith(".vh") || s.endsWith(".svh") || s
        .endsWith(".vr")
    } ++ xilinxIpSources.filter(s => s.endsWith(".v") || s.endsWith(".sv"))
    
    val vhdlSourcePaths = rtlSourcesPaths.filter { s =>
      s.endsWith(".vhd") || s.endsWith(".vhdl")
    } ++ xilinxIpSources.filter(s => s.endsWith(".vhd") || s.endsWith(".vhdl"))

    config.rtlSourcesPaths
      .filter { s =>
        s.endsWith(".bin") || s.endsWith(".mem") || s.endsWith(".hex")
      }
      .foreach { path =>
        FileUtils.copyFileToDirectory(new File(path), new File(workspacePath))
      }

    val fileList = (verilogSourcePaths ++ vhdlSourcePaths).mkString("\n")
    val fileListFile = new PrintWriter(
      new File(s"$workspacePath/filelist.f")
    )
    fileListFile.write(fileList)
    fileListFile.close()

    val simWaveSource =
      s"""
         |`timescale $timeScale
         |module __simulation_def;
         |initial begin
         |  $$fsdbDumpfile("$fullWaveName.fsdb");
         |  $$fsdbDumpvars(${config.waveDepth}, $toplevelName);
         |  $$fsdbDumpflush;
         |end
         |endmodule""".stripMargin
    val simulationDefSourceFile = new PrintWriter(
      new File(
        s"$workspacePath/rtl/" ++
          "__simulation_def.v"
      )
    )
    simulationDefSourceFile.write(simWaveSource)
    simulationDefSourceFile.close()

    val fsdbv = waveFormat match {
      case WaveFormat.FSDB => " ./rtl/__simulation_def.v"
      case _               => " "
    }
    val topUnits = waveFormat match {
      case WaveFormat.FSDB => toplevelName + " __simulation_def"
      case _               => toplevelName
    }

    def analyzeSource(): Unit = {
      if (vhdlSourcePaths.nonEmpty) {
        val vhdlanCommand = Seq(
          "vhdlan",
          vhdlanFlags(),
          vhdlSourcePaths.mkString(" ")
        ).mkString(" ")
        println(s"[VHDLAN] $vhdlanCommand")
        doCmd(
          vhdlanCommand,
          new File(workspacePath),
          s"Analysis of the $toplevelName failed"
        )
      }
      if (verilogSourcePaths.nonEmpty) {
        val vloganCommand = Seq(
          "vlogan",
          vloganFlags(),
          verilogSourcePaths.mkString(" ") + fsdbv
        ).mkString(" ")
        println(s"[VLOGAN] $vloganCommand")
        doCmd(
          vloganCommand,
          new File(workspacePath),
          s"Analysis of the $toplevelName failed"
        )
      }
    }

    def elaborate(): Unit = {
      val vcsCommand = Seq(
        "vcs",
        vcsFlags(),
        topUnits
      ).mkString(" ")
      println(s"[VCS] $vcsCommand")
      doCmd(
        vcsCommand,
        new File(workspacePath),
        s"Elaboration of $toplevelName failed"
      )
    }

    println(f"[Progress] VCS compilation started.")
    setupEnvironment()
    println(f"[Progress] VCS user environment setup.")
    val startAt = System.nanoTime()
    analyzeSource()
    elaborate()
    val deltaTime = (System.nanoTime() - startAt) * 1e-9
    println(f"[Progress] VCS compilation done in $deltaTime%1.3f s")
  }

  class LoggerPrintWithTerminationFilter extends ProcessLogger {
    var terminationOfSimulation: Boolean = false
    private def printWithFilter(s: => String): Unit = {
      if (s.contains("Unexpected termination of the simulation")) {
        terminationOfSimulation = true
      }
      println(s)
    }
    override def err(s: => String): Unit = { printWithFilter(s) }
    override def out(s: => String): Unit = { printWithFilter(s) }
    override def buffer[T](f: => T) = f
  }

  def runSimulation(sharedMemIface: SharedMemIface, testName: String): Thread = {
    val thread = new Thread(new Runnable {
      val iface = sharedMemIface
      val logger = new LoggerPrintWithTerminationFilter()
      def run(): Unit = {
        val runCommand = Seq(s"./$toplevelName", config.flags.getRunFlags).mkString(" ")
        println(s"[SIMV] $runCommand")
        val retCode = Process(runCommand, new File(workspacePath)).!(logger)
        if (retCode != 0 && !logger.terminationOfSimulation) {
          iface.set_crashed(retCode)
          println(s"Simulation of $toplevelName failed")
        }
      }
    })

    thread.setDaemon(true)
    thread.start()
    thread
  }
}
