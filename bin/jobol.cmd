@echo off
rem jobol launcher. Finds jobol.jar in ..\lib (release layout) or ..\target (local build).
rem JAVA_HOME selects the JVM (Java 17 or newer); JAVA_OPTS adds JVM options; JOBOL_CLASSPATH adds jars
rem (a JDBC driver, for EXEC SQL).
setlocal
set "JOBOL_HOME=%~dp0.."
set "JOBOL_JAR=%JOBOL_HOME%\lib\jobol.jar"
if not exist "%JOBOL_JAR%" set "JOBOL_JAR=%JOBOL_HOME%\target\jobol.jar"
if not exist "%JOBOL_JAR%" (
  echo jobol: jobol.jar not found in %JOBOL_HOME%\lib or %JOBOL_HOME%\target 1>&2
  exit /b 2
)
set "JOBOL_CP=%JOBOL_JAR%"
if defined JOBOL_CLASSPATH set "JOBOL_CP=%JOBOL_JAR%;%JOBOL_CLASSPATH%"
set "JAVA_EXE=java"
if defined JAVA_HOME set "JAVA_EXE=%JAVA_HOME%\bin\java"
"%JAVA_EXE%" %JAVA_OPTS% -cp "%JOBOL_CP%" jobol.main %*
exit /b %ERRORLEVEL%
