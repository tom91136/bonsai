/*
rule = FilenameConventions
 */
package fix

object FilenameConventions {}

@main def run(): Unit = ()

object Grouped /* assert: FilenameConventions.top-level-filename
       ^^^^^^^
top-level declaration Grouped in FilenameConventions.scala must be named FilenameConventions or nested in object FilenameConventions
*/
