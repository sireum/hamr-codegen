import java.nio.file.*;
import java.util.*;
import java.util.stream.*;

import org.eclipse.emf.ecore.resource.Resource;
import org.eclipse.xtext.diagnostics.Severity;
import org.eclipse.xtext.resource.XtextResource;
import org.eclipse.xtext.util.CancelIndicator;
import org.eclipse.xtext.validation.*;
import org.omg.sysml.interactive.SysMLInteractive;

/**
 * Checks one HAMR SysML model directory with the OMG SysML v2 pilot implementation: loads the pilot's
 * standard library, the AADL libraries (sysml-aadl-libraries) and the model's .sysml files, validates the
 * model's files as the pilot does, prints each error, and exits with 1 if there is any.
 *
 *   java -cp <jupyter-sysml-kernel-*-all.jar> PilotCheck.java <sysml.library> <sysml-aadl-libraries> <model dir>
 *
 * Used by pilot-check.sh, one process per model directory (loading several models into one process can
 * give spurious errors).
 */
public class PilotCheck {

  static List<Path> sysmlFiles(Path dir) throws Exception {
    try (Stream<Path> w = Files.walk(dir, FileVisitOption.FOLLOW_LINKS)) {
      return w.filter(p -> p.toString().endsWith(".sysml")).sorted().toList();
    }
  }

  public static void main(String[] args) throws Exception {
    Path library = Paths.get(args[0]), aadl = Paths.get(args[1]), model = Paths.get(args[2]).toRealPath();
    SysMLInteractive pilot = SysMLInteractive.createInstance();
    pilot.setVerbose(false);
    pilot.loadLibrary(library.toString());
    for (Path f : sysmlFiles(aadl)) pilot.getResource(f.toRealPath().toString());
    List<Resource> models = new ArrayList<>();
    for (Path f : sysmlFiles(model)) models.add(pilot.getResource(f.toRealPath().toString()));
    int errors = 0, warnings = 0;
    for (Resource r : models) {
      IResourceValidator v = ((XtextResource) r).getResourceServiceProvider().getResourceValidator();
      for (Issue i : v.validate(r, CheckMode.ALL, CancelIndicator.NullImpl)) {
        if (i.getSeverity() == Severity.ERROR) {
          errors++;
          Path file = Paths.get(r.getURI().toFileString());
          System.out.println("  error: " + model.relativize(file) + ":" + i.getLineNumber() + ":" + i.getColumn() + ": " + i.getMessage());
        } else {
          warnings++;
        }
      }
    }
    System.out.println("  " + models.size() + " files, " + errors + " errors, " + warnings + " warnings");
    System.exit(errors == 0 ? 0 : 1);
  }
}
