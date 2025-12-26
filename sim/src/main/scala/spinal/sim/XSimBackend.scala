package spinal.sim

import java.nio.file.Paths
import java.io.{File, PrintWriter, BufferedInputStream, FileInputStream}
import java.lang.Thread
import java.security.MessageDigest
import scala.io.Source
import org.apache.commons.io.FileUtils

import scala.collection.mutable.ArrayBuffer
import scala.concurrent.Future
import scala.concurrent.ExecutionContext.Implicits.global
import scala.sys.process._
import spinal.sim.xsi._

import scala.collection.mutable
import scala.util.Properties

case class XSimBackendConfig(
                             val rtlIncludeDirs : ArrayBuffer[String] = ArrayBuffer[String](),
                             val rtlSourcesPaths: ArrayBuffer[String] = ArrayBuffer[String](),
                             val ipTclSourcesPaths: ArrayBuffer[String] = ArrayBuffer[String](),
                             var xciSourcesPaths: ArrayBuffer[String] = ArrayBuffer[String](),
                             var bdSourcesPaths: ArrayBuffer[String] = ArrayBuffer[String](),
                             var xilinxDevice:String = "xc7vx485tffg1157-1",
                             var CC: String             = "g++",
                             var toplevelName: String   = null,
                             var workspacePath: String  = null,
                             var workspaceName: String  = null,
                             var wavePath: String       = null,
                             var waveFormat: WaveFormat = WaveFormat.NONE,
                             var userSimulationScript: String = null,
                             var xelabFlags: Array[String] = null,
                             var timePrecision: String = null,
                             var maxCacheEntries: Int   = 100,
                             var cachePath: String      = null
                           )

object XSimBackend {
  private val cacheGlobalLock = new Object()
  private val cachePathLockMap = new mutable.WeakHashMap[String, Object]()
}

class XSimBackend(config: XSimBackendConfig) extends Backend {
  import Backend._
  import scala.collection.JavaConverters._
  
  override def isBufferedWrite: Boolean = false
  val rtlIncludeDirs = config.rtlIncludeDirs
  val rtlSourcesPaths = config.rtlSourcesPaths
  val ipTclSourcesPaths = config.ipTclSourcesPaths
  val xciSourcesPaths = config.xciSourcesPaths
  val bdSourcesPaths = config.bdSourcesPaths
  val CC = config.CC
  val toplevelName = config.toplevelName
  val workspacePath = config.workspacePath
  val workspaceName = config.workspaceName
  val wavePath = config.wavePath
  val waveFormat = config.waveFormat
  val xilinxDevice = config.xilinxDevice
  
  // Cache configuration
  val cachePath = config.cachePath
  val cacheEnabled = cachePath != null
  val maxCacheEntries = config.maxCacheEntries
  
  def cacheGlobalSynchronized(function: => Unit) = {
    if (cacheEnabled) {
      XSimBackend.cacheGlobalLock.synchronized {
        function
      }
    } else {
      function
    }
  }

  def cacheSynchronized(cacheFile: File)(function: => Unit): Unit = {
    if (cacheEnabled) {
      val lock = XSimBackend.cachePathLockMap.synchronized {
        XSimBackend.cachePathLockMap.getOrElseUpdate(cacheFile.getCanonicalPath(), new Object())
      }

      lock.synchronized {
        function
      }
    } else {
      function
    }
  }

  val format: WaveFormat = {
    val availableFormats = Array(WaveFormat.WDB, WaveFormat.DEFAULT, WaveFormat.NONE)
    if (availableFormats contains waveFormat){
      if (format == WaveFormat.DEFAULT) {
        WaveFormat.WDB
      } else {
        waveFormat
      }
    } else {
      println("Wave format " + waveFormat + " not supported by XSim")
      WaveFormat.NONE
    }
  }
  val hasWave = if (format != WaveFormat.NONE) { "true" } else { "false" }

  def vivadoPath(s: String): String = {
    Paths.get(s).toAbsolutePath.toString.replace("\\", "/")
  }
  val rtlAbsoluteSourcesPaths = (rtlSourcesPaths ++ rtlIncludeDirs) map vivadoPath
  val ipTclAbsoluteSourcesPaths = ipTclSourcesPaths map vivadoPath
  val xciAbsoluteSourcesPaths = xciSourcesPaths map vivadoPath
  val bdAbsoluteSourcesPaths = bdSourcesPaths map vivadoPath

  val scriptName = "spinal_xsim.tcl"
  val headerName = "spinal_xsim.h"
  val workPath = s"${workspacePath}/${workspaceName}"
  val projectName = toplevelName + "_xsim"
  val scriptPath = new File(s"${workPath}/$scriptName").getAbsolutePath
  val headerPath = new File(s"${workPath}/$headerName").getAbsolutePath
  val fixScriptPath = new File(s"${workPath}/sed.sh").getAbsolutePath

  val scriptSuffix = {
    if (isWindows) {
      ".bat"
    } else {
      ".sh"
    }
  }
  val simulateDir        = s"${workPath}/${toplevelName}_xsim.sim/sim_1/behav/xsim"
  val simulatePath       = new File(simulateDir).getAbsolutePath
  val compilePath        = s"${simulatePath}/compile.${scriptSuffix}"
  val elaboratePath      = s"${simulatePath}/elaborate.${scriptSuffix}"

  val isMsys = sys.env.get("MSYSTEM").isDefined

  val msys2Shell = {
    if (isWindows) {
      if (isMsys) { // SBT Called from Msys
        "sh"
      } else { // SBT Called from CMD
        val msys2ShellPath =
          sys.env.getOrElse("MSYS2_ROOT", "C:\\msys64") + "\\msys2_shell.cmd"
        if (!new File(msys2ShellPath).exists) {
          throw new Exception(
            "MSYS2 Shell not found! Please Setup you MSYS2_ROOT Environment Variable."
          )
        }
        msys2ShellPath + " -defterm -here -no-start -mingw64"
      }
    } else {
      ""
    }
  }

  val vivadoHome = sys.env.getOrElse(
    "VIVADO_HOME",
    throw new Exception(
      "VIVADO_HOME not found! Setup your vivado environment first."
    )
  )
  val vivadoBinPath = new File(s"${vivadoHome}/bin").getAbsolutePath

  def doCmd(command: String, cwd: File, message : String, extraEnv: Seq[(String, String)] = Seq.empty) : Unit = {
    val logger = new Logger()
    if(Process(command, cwd, extraEnv :_*)! (logger) != 0){
      println(logger.logs)
      throw new Exception(message)
    }
  }
  def doCmdVivado(command: String, cwd: File, message: String, extraEnv: Seq[(String, String)] = Seq.empty) = {
    val cmdVivado =
      if (isWindows) {
        if (isMsys) {
          s"sh ${vivadoBinPath}/setEnvAndRunCmd.sh ${command}"
        } else {
          s"cmd /c ${vivadoBinPath}/setEnvAndRunCmd.bat ${command}"
        }
      } else {
        s"${vivadoBinPath}/setEnvAndRunCmd.sh ${command}"
      }

    doCmd(cmdVivado, cwd, message, extraEnv)
  }
  def doCmdMys2(command: String, cwd: File, message: String, extraEnv: Seq[(String, String)] = Seq.empty) : Unit = {
    val cmdMsys2 = s""" $msys2Shell -c "$command" """.trim
    doCmd(cmdMsys2, cwd, message, extraEnv)
  }


  class Logger extends ProcessLogger {
    val logs = new StringBuilder()
    override def err(s: => String): Unit = { logs ++= (s + Properties.lineSeparator) }
    override def out(s: => String): Unit = { logs ++= (s + Properties.lineSeparator) }
    override def buffer[T](f: => T) = f
  }

  def generateScript() = {
    val findFiles =
      """
         |proc findFiles { basedir pattern } {
         |
         |   # Fix the directory name, this ensures the directory name is in the
         |   # native format for the platform and contains a final directory seperator
         |   set basedir [string trimright [file join [file normalize $basedir] { }]]
         |   set fileList {}
         |
         |   # Look in the current directory for matching files, -type {f r}
         |   # means ony readable normal files are looked at, -nocomplain stops
         |   # an error being thrown if the returned list is empty
         |   foreach fileName [glob -nocomplain -type {f r} -path $basedir $pattern] {
         |       lappend fileList $fileName
         |   }
         |
         |   # Now look for any sub direcories in the current directory
         |   foreach dirName [glob -nocomplain -type {d  r} -path $basedir *] {
         |       # Recusively call the routine on the sub directory and append any
         |       # new files to the results
         |       set subDirList [findFiles $dirName $pattern]
         |       if { [llength $subDirList] > 0 } {
         |           foreach subDirFile $subDirList {
         |               lappend fileList $subDirFile
         |           }
         |       }
         |   }
         |   return $fileList
         |}
         |
         |""".stripMargin

    val createProject = s"create_project -force $projectName -part $xilinxDevice"
    val importRtl = rtlAbsoluteSourcesPaths map { p =>
      s"import_files -force $p"
    }
    val importXsi = xciAbsoluteSourcesPaths map { p =>
      s"import_files -force -quiet [findFiles $p *.{xci,xcix}]"
    }
    val importBd = bdAbsoluteSourcesPaths map { p =>
      s"import_files -force -quiet [findFiles $p *.bd]"
    }
    val sourceIpTcl = ipTclAbsoluteSourcesPaths.map(p => s"source $p").mkString("\n")

    val moreOptions = mutable.ArrayBuffer[String]()
    if (config.xelabFlags != null) {
      moreOptions ++= config.xelabFlags
    }
    if (config.timePrecision != null) {
      val timePrecision = config.timePrecision.replace(" ","")
      moreOptions += "-override_timeprecision"
      moreOptions += "-timescale " + timePrecision + "/" + timePrecision
      moreOptions += "-timeprecision_vhdl " + timePrecision
    }

    val generateSimulateScriptPre =
      s"""
        |update_compile_order -fileset sources_1
        |set_property top $toplevelName [get_fileset sim_1]
        |set_property -name {xelab.dll} -value {1} -objects [get_filesets sim_1]
        |set_property -name {xelab.more_options} -value {${moreOptions.mkString(" ")}} -objects [get_filesets sim_1]
        |""".stripMargin

    val generateSimulateScriptPost =
      s"""
        |launch_simulation -scripts_only
        |close_project
        |""".stripMargin

    if (config.userSimulationScript == null) {
      config.userSimulationScript = ""
    }

    val script = Seq(findFiles,
      createProject,
      sourceIpTcl,
      importRtl.mkString("\n"),
      importXsi.mkString("\n"),
      importBd.mkString("\n"),
      generateSimulateScriptPre,
      config.userSimulationScript,
      generateSimulateScriptPost).mkString("\n")

    val outFile = new java.io.FileWriter(scriptPath)
    outFile.write(script)
    outFile.flush()
    outFile.close()

    var vivadoScriptPath = scriptPath.replace("\\", "/")
    if (isWindows) vivadoScriptPath = s""""$vivadoScriptPath""""
    val command =  s""" vivado -mode batch -source $vivadoScriptPath """.trim
    doCmdVivado(command,
      new File(workPath),
      "Generation of vivado script failed")
  }

  def getScriptCommand(cmd: String) = {
    if (isWindows) {
      s"${simulatePath}\\${cmd}.bat"
    } else {
      s"${simulatePath}/${cmd}.sh"
    }
  }

  def runScript() = {
    doCmdVivado(getScriptCommand("compile"),
      new File(simulatePath),
      "run compile failed")
    doCmdVivado(getScriptCommand("elaborate"),
      new File(simulatePath),
      "run elaborate failed")
      val simDesignDir = s"${simulatePath}/xsim.dir"
      FileUtils.copyDirectory(new File(simDesignDir), new File("xsim.dir"))
  }

  def compileDriver() = {
    val java_home = System.getProperty("java.home")
    assert(java_home != "" && java_home != null, "JAVA_HOME need to be set")
    val jdk = java_home.replace("/jre","").replace("\\jre","")
    val jdkIncludes = if (isWindows) {
      FileUtils.copyDirectory(new File(s"$jdk\\include"), new File(s"${workspacePath}\\${workspaceName}\\jniIncludes"))
      s"jniIncludes"
    } else {
      jdk + "/include"
    }

    val xsim = Paths.get(vivadoHome, "data", "xsim").toAbsolutePath.toString
    val xsimIncludes = if (isWindows) {
      FileUtils.copyDirectory(new File(s"$xsim\\include"), new File(s"${workspacePath}\\${workspaceName}\\xsimIncludes"))
      s"xsimIncludes"
    } else {
      xsim + "/include"
    }

    val dylibSuffix = if (isWindows) {
      "dll"
    } else {
      "so"
    }

    val simKernel = s"librdi_simulator_kernel.${dylibSuffix}"
    val simDesign = s"xsim.dir/${toplevelName}_behav/xsimk.${dylibSuffix}"
    val header =
      s"""
         |#define SIM_KERNEL "${simKernel}"
         |#define SIM_DESIGN "${simDesign}"
         |#define SIM_WAVE   "${wavePath}"
         |#define SIM_HAS_WAVE ${hasWave}
         |""".stripMargin

    val outFile = new java.io.FileWriter(headerPath)
    outFile.write(header)
    outFile.flush()
    outFile.close()

    val cppSourceList = List(
      "XSIIface_wrap.cxx",
      "XSIIface.cpp",
      "xsi_loader.cpp"
    )
    val cppHeaderList = List(
      "XSIIface.hpp",
      "xsi_loader.h",
      "xsi_shared_lib.h"
    )

    (cppSourceList ++ cppHeaderList) foreach { name =>
      val sourceFile = new PrintWriter(new File(s"${workspacePath}/${workspaceName}/${name}"))
      val stream = getClass.getResourceAsStream(s"/${name}")
      sourceFile.write(scala.io.Source.fromInputStream(stream).mkString)
      sourceFile.close
    }

    val driver = s"spinal_xsim.${dylibSuffix}"
    val driverPath = new File(s"${workspacePath}/${workspaceName}/${driver}").getAbsolutePath
    val ldFlags = if (isLinux) List("-lrt", "-ldl") else List()
    val cFlags = List(
      s"-I$jdkIncludes",
      s"-I$xsimIncludes",
      s"-I$jdkIncludes/${if(isWindows)"win32" else (if(isMac) "darwin" else "linux")}",
      "-fPIC",
      "-m64",
      "-shared",
      "-Wno-attributes",
      s"-o ${driver}",
      cppSourceList.mkString(" "),
      ldFlags.mkString(" ")
    )

    val gccCmd = Seq(CC, cFlags.mkString(" ")).mkString(" ")
    if (isWindows) {
      doCmdMys2(
        gccCmd,
        new File(s"${workspacePath}/${workspaceName}"),
        "Compilation of driver failed"
      )
    } else {
      doCmd(
        gccCmd,
        new File(s"${workspacePath}/${workspaceName}"),
        "Compilation of driver failed"
      )
    }
    System.load(driverPath)
  }

  def getInterface() = {
    val xsiIface = new XSIIface()
    xsiIface
  }

  // Cache calculation and management
  var workspaceCacheDir: File = null
  var hashCacheDir: File = null

  def calculateCacheHash(debug: Boolean = false): String = {
    val md = MessageDigest.getInstance("SHA-1")

    if (debug) println(s"[Debug] === Cache hash calculation for $toplevelName ===")
    
    if (debug) println(s"[Debug] [String Value] cachePath: $cachePath")
    md.update(cachePath.getBytes())
    md.update(0.toByte)

    if (debug) println(s"[Debug] [String Value] xilinxDevice: $xilinxDevice")
    md.update(xilinxDevice.getBytes())
    md.update(0.toByte)

    if (debug) println(s"[Debug] [String Value] toplevelName: $toplevelName")
    md.update(toplevelName.getBytes())
    md.update(0.toByte)

    if (debug) println(s"[Debug] [String Value] waveFormat: $waveFormat")
    md.update(waveFormat.toString.getBytes())
    md.update(0.toByte)

    if (config.xelabFlags != null) {
      val flags = config.xelabFlags.mkString(" ")
      if (debug) println(s"[Debug] [String Value] xelabFlags: $flags")
      md.update(flags.getBytes())
    }
    md.update(0.toByte)

    if (config.timePrecision != null) {
      if (debug) println(s"[Debug] [String Value] timePrecision: ${config.timePrecision}")
      md.update(config.timePrecision.getBytes())
    }
    md.update(0.toByte)

    if (config.userSimulationScript != null) {
      if (debug) println(s"[Debug] [String Value] userSimulationScript: ${config.userSimulationScript}")
      md.update(config.userSimulationScript.getBytes())
    }
    md.update(0.toByte)

    def hashFile(md: MessageDigest, file: File) = {
      if (debug) println(s"[Debug] [File Content] ${file.getAbsolutePath}")
      val bis = new BufferedInputStream(new FileInputStream(file))
      try {
        val buf = new Array[Byte](1024)

        Iterator.continually(bis.read(buf, 0, buf.length))
          .takeWhile(_ >= 0)
          .foreach(md.update(buf, 0, _))
      } finally {
        bis.close()
      }
    }

    rtlIncludeDirs.foreach { dirname =>
      if (debug) println(s"[Debug] [Directory Scan] Include dir: $dirname")
      FileUtils.listFiles(new File(dirname), null, true).asScala.foreach { file =>
        hashFile(md, file)
        md.update(0.toByte)
      }
      md.update(0.toByte)
    }

    rtlSourcesPaths.foreach { filename =>
      hashFile(md, new File(filename))
      md.update(0.toByte)
    }

    ipTclSourcesPaths.foreach { filename =>
      hashFile(md, new File(filename))
      md.update(0.toByte)
    }

    xciSourcesPaths.foreach { dirname =>
      val dir = new File(dirname)
      if (dir.isDirectory) {
        if (debug) println(s"[Debug] [Directory Scan] XCI dir: $dirname")
        FileUtils.listFiles(dir, Array("xci", "xcix"), true).asScala.foreach { file =>
          hashFile(md, file)
          md.update(0.toByte)
        }
      }
      md.update(0.toByte)
    }

    bdSourcesPaths.foreach { dirname =>
      val dir = new File(dirname)
      if (dir.isDirectory) {
        if (debug) println(s"[Debug] [Directory Scan] BD dir: $dirname")
        FileUtils.listFiles(dir, Array("bd"), true).asScala.foreach { file =>
          hashFile(md, file)
          md.update(0.toByte)
        }
      }
      md.update(0.toByte)
    }

    val digest = md.digest()
    val hashStr = digest.map(b => f"${b & 0xFF}%02x").mkString("")
    if (debug) println(s"[Debug] === Calculated hash: $hashStr ===")
    hashStr
  }

  def manageCacheEntries(): Unit = {
    cacheGlobalSynchronized {
      val cacheDir = new File(cachePath)
      if (cacheDir.isDirectory()) {
        if (maxCacheEntries > 0) {
          val cacheEntriesArr = cacheDir.listFiles()
            .filter(_.isDirectory())
            .sortBy(_.lastModified())

          val cacheEntries = cacheEntriesArr.toBuffer
          val cacheEntryFound = workspaceCacheDir.isDirectory()
          // Determine how many cache entries we want to keep:
          // - if the current workspace cache entry already exists, allow up to maxCacheEntries
          // - if it does not exist yet, keep one slot free to create it (maxCacheEntries - 1)
          val targetCacheEntries =
            if (cacheEntryFound) maxCacheEntries else math.max(0, maxCacheEntries - 1)

          while (cacheEntries.length > targetCacheEntries) {
            if (cacheEntries(0).getCanonicalPath() != hashCacheDir.getCanonicalPath()) {
              cacheSynchronized(cacheEntries(0)) {
                FileUtils.deleteQuietly(cacheEntries(0))
              }
            }
            cacheEntries.remove(0)
          }
        }
      }
    }
  }

  def compileWithCache(debug: Boolean = false): Unit = {
    if (cacheEnabled) {
      val hash = calculateCacheHash(debug)
      workspaceCacheDir = new File(s"${cachePath}/${hash}/${workspaceName}")
      hashCacheDir = new File(s"${cachePath}/${hash}")
      if (debug) println(s"[Debug] Cache directory: ${workspaceCacheDir.getAbsolutePath}")
      
      manageCacheEntries()
    }

    cacheSynchronized(if (hashCacheDir != null) hashCacheDir else new File(workPath)) {
      var useCache = false
      val dylibSuffix = if (isWindows) "dll" else "so"

      if (cacheEnabled) {
        if (debug) println(s"[Debug] Checking cache validity...")
        val workspaceCacheDirExists = workspaceCacheDir.isDirectory()
        if (debug) println(s"[Debug] [Cache Check] workspaceCacheDir exists: $workspaceCacheDirExists (${workspaceCacheDir.getAbsolutePath})")
        
        if (workspaceCacheDirExists) {
          // Check if cached files exist
          val cachedXsimDir = new File(workspaceCacheDir, "xsim.dir")
          val cachedDriverPath = new File(workspaceCacheDir, s"spinal_xsim.${dylibSuffix}")
          val cachedHeaderPath = new File(workspaceCacheDir, headerName)
          val cachedSimDir = new File(workspaceCacheDir, s"${projectName}.sim")
          
          val xsimDirExists = cachedXsimDir.isDirectory()
          val driverExists = cachedDriverPath.exists()
          val headerExists = cachedHeaderPath.exists()
          val simDirExists = cachedSimDir.isDirectory()
          
          if (debug) println(s"[Debug] [Cache Check] xsim.dir exists: $xsimDirExists (${cachedXsimDir.getAbsolutePath})")
          if (debug) println(s"[Debug] [Cache Check] driver exists: $driverExists (${cachedDriverPath.getAbsolutePath})")
          if (debug) println(s"[Debug] [Cache Check] header exists: $headerExists (${cachedHeaderPath.getAbsolutePath})")
          if (debug) println(s"[Debug] [Cache Check] sim dir exists: $simDirExists (${cachedSimDir.getAbsolutePath})")
          
          if (xsimDirExists && driverExists && headerExists && simDirExists) {
            println("[info] Found cached XSim binaries")
            useCache = true
          } else {
            if (debug) println(s"[Debug] [Cache MISS] Missing required cache files:")
            if (debug && !xsimDirExists) println(s"[Debug]   - xsim.dir")
            if (debug && !driverExists) println(s"[Debug]   - spinal_xsim.${dylibSuffix}")
            if (debug && !headerExists) println(s"[Debug]   - $headerName")
            if (debug && !simDirExists) println(s"[Debug]   - ${projectName}.sim")
          }
        } else {
          if (debug) println(s"[Debug] [Cache MISS] Cache directory does not exist")
        }
      } else {
        if (debug) println(s"[Debug] Cache is disabled")
      }

      if (!useCache) {
        if (debug) println(s"[Debug] Starting full compilation...")
        // Clean and create workspace
        FileUtils.deleteQuietly(new File(s"${workPath}"))
        FileUtils.deleteQuietly(new File("xsim.dir"))
        new File(workPath).mkdirs()
        
        // Full compilation
        generateScript()
        runScript()
        compileDriver()
        
        // Save to cache
        if (cacheEnabled) {
          FileUtils.deleteQuietly(workspaceCacheDir)
          workspaceCacheDir.mkdirs()
          
          // Copy xsim.dir to cache
          FileUtils.copyDirectory(new File("xsim.dir"), new File(workspaceCacheDir, "xsim.dir"))
          
          // Copy driver to cache
          FileUtils.copyFile(
            new File(s"${workPath}/spinal_xsim.${dylibSuffix}"),
            new File(workspaceCacheDir, s"spinal_xsim.${dylibSuffix}")
          )
          
          // Copy header file for reference
          FileUtils.copyFile(
            new File(headerPath),
            new File(workspaceCacheDir, headerName)
          )
          
          // Copy Vivado project file (.xpr)
          val vivadoProjectFile = new File(s"${workPath}/${projectName}.xpr")
          if (vivadoProjectFile.exists()) {
            FileUtils.copyFile(vivadoProjectFile, new File(workspaceCacheDir, s"${projectName}.xpr"))
          }
          
          // Copy the simulation directory which contains elaborate/compile results
          val simDir = new File(s"${workPath}/${projectName}.sim")
          if (simDir.isDirectory()) {
            FileUtils.copyDirectory(simDir, new File(workspaceCacheDir, s"${projectName}.sim"))
          }
          
          // Copy sources directory
          val srcsDir = new File(s"${workPath}/${projectName}.srcs")
          if (srcsDir.isDirectory()) {
            FileUtils.copyDirectory(srcsDir, new File(workspaceCacheDir, s"${projectName}.srcs"))
          }
          
          // Copy generated sources (if any)
          val genDir = new File(s"${workPath}/${projectName}.gen")
          if (genDir.isDirectory()) {
            FileUtils.copyDirectory(genDir, new File(workspaceCacheDir, s"${projectName}.gen"))
          }
          
          // Copy IP user files (contains generated IP outputs)
          val ipUserFilesDir = new File(s"${workPath}/${projectName}.ip_user_files")
          if (ipUserFilesDir.isDirectory()) {
            FileUtils.copyDirectory(ipUserFilesDir, new File(workspaceCacheDir, s"${projectName}.ip_user_files"))
          }
          
          // Copy cache directory (Vivado IP cache)
          val vivadoCacheDir = new File(s"${workPath}/${projectName}.cache")
          if (vivadoCacheDir.isDirectory()) {
            FileUtils.copyDirectory(vivadoCacheDir, new File(workspaceCacheDir, s"${projectName}.cache"))
          }
          
          // Copy hardware directory
          val hwDir = new File(s"${workPath}/${projectName}.hw")
          if (hwDir.isDirectory()) {
            FileUtils.copyDirectory(hwDir, new File(workspaceCacheDir, s"${projectName}.hw"))
          }
          
          FileUtils.touch(hashCacheDir)
        }
      } else {
        // Use cached files
        FileUtils.deleteQuietly(new File(s"${workPath}"))
        FileUtils.deleteQuietly(new File("xsim.dir"))
        new File(workPath).mkdirs()
        
        // Copy xsim.dir from cache
        FileUtils.copyDirectory(new File(workspaceCacheDir, "xsim.dir"), new File("xsim.dir"))
        
        // Copy driver from cache
        FileUtils.copyFile(
          new File(workspaceCacheDir, s"spinal_xsim.${dylibSuffix}"),
          new File(s"${workPath}/spinal_xsim.${dylibSuffix}")
        )
        
        // Copy header file from cache
        FileUtils.copyFile(
          new File(workspaceCacheDir, headerName),
          new File(headerPath)
        )
        
        // Restore Vivado project file (.xpr)
        val cachedVivadoProjectFile = new File(workspaceCacheDir, s"${projectName}.xpr")
        if (cachedVivadoProjectFile.exists()) {
          FileUtils.copyFile(cachedVivadoProjectFile, new File(s"${workPath}/${projectName}.xpr"))
        }
        
        // Restore simulation directory
        val cachedSimDir = new File(workspaceCacheDir, s"${projectName}.sim")
        if (cachedSimDir.isDirectory()) {
          FileUtils.copyDirectory(cachedSimDir, new File(s"${workPath}/${projectName}.sim"))
        }
        
        // Restore sources directory
        val cachedSrcsDir = new File(workspaceCacheDir, s"${projectName}.srcs")
        if (cachedSrcsDir.isDirectory()) {
          FileUtils.copyDirectory(cachedSrcsDir, new File(s"${workPath}/${projectName}.srcs"))
        }
        
        // Restore generated sources
        val cachedGenDir = new File(workspaceCacheDir, s"${projectName}.gen")
        if (cachedGenDir.isDirectory()) {
          FileUtils.copyDirectory(cachedGenDir, new File(s"${workPath}/${projectName}.gen"))
        }
        
        // Restore IP user files
        val cachedIpUserFilesDir = new File(workspaceCacheDir, s"${projectName}.ip_user_files")
        if (cachedIpUserFilesDir.isDirectory()) {
          FileUtils.copyDirectory(cachedIpUserFilesDir, new File(s"${workPath}/${projectName}.ip_user_files"))
        }
        
        // Restore Vivado cache directory
        val cachedVivadoCacheDir = new File(workspaceCacheDir, s"${projectName}.cache")
        if (cachedVivadoCacheDir.isDirectory()) {
          FileUtils.copyDirectory(cachedVivadoCacheDir, new File(s"${workPath}/${projectName}.cache"))
        }
        
        // Restore hardware directory
        val cachedHwDir = new File(workspaceCacheDir, s"${projectName}.hw")
        if (cachedHwDir.isDirectory()) {
          FileUtils.copyDirectory(cachedHwDir, new File(s"${workPath}/${projectName}.hw"))
        }
        
        // Load the driver
        val driverPath = new File(s"${workPath}/spinal_xsim.${dylibSuffix}").getAbsolutePath
        System.load(driverPath)
        
        FileUtils.touch(hashCacheDir)
      }
    }
  }

  // Execute compilation with cache support
  compileWithCache(false)
}
