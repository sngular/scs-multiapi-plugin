/*
 *  This Source Code Form is subject to the terms of the Mozilla Public
 *  * License, v. 2.0. If a copy of the MPL was not distributed with this
 *  * file, You can obtain one at https://mozilla.org/MPL/2.0/.
 */

package com.sngular.api.generator.plugin;

import java.io.File;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import com.sngular.api.generator.plugin.asyncapi.AsyncApiGenerator;
import com.sngular.api.generator.plugin.asyncapi.parameter.SpecFile;
import com.sngular.api.generator.plugin.asyncapi.template.TemplateFactory;
import com.sngular.api.generator.plugin.common.model.SpringBootVersion;
import com.sngular.api.generator.plugin.exception.GeneratedSourceFolderException;
import com.sngular.api.generator.plugin.resolver.MavenSpecArtifactResolver;
import org.apache.maven.model.Resource;
import org.apache.maven.plugin.AbstractMojo;
import org.apache.maven.plugins.annotations.Component;
import org.apache.maven.plugins.annotations.LifecyclePhase;
import org.apache.maven.plugins.annotations.Mojo;
import org.apache.maven.plugins.annotations.Parameter;
import org.apache.maven.plugins.annotations.ResolutionScope;
import org.apache.maven.project.MavenProject;
import org.eclipse.aether.RepositorySystem;
import org.eclipse.aether.RepositorySystemSession;
import org.eclipse.aether.repository.RemoteRepository;

@SuppressWarnings("checkstyle:ClassDataAbstractionCoupling")
@Mojo(name = "asyncapi-generation", defaultPhase = LifecyclePhase.GENERATE_SOURCES, requiresDependencyResolution = ResolutionScope.COMPILE)
public final class OpenAsyncMojo extends AbstractMojo {

  @Parameter(defaultValue = "${project}", required = true, readonly = true)
  private MavenProject project;

  @Component
  private RepositorySystem repositorySystem;

  @Parameter(defaultValue = "${repositorySystemSession}", required = true, readonly = true)
  private RepositorySystemSession repositorySession;

  @Parameter(defaultValue = "${project.remoteProjectRepositories}", required = true, readonly = true)
  private List<RemoteRepository> remoteRepositories;

  @Parameter(defaultValue = "${project.build.directory}", required = true, readonly = true)
  private File targetFolder;

  @Parameter(property = "specFiles")
  private List<SpecFile> specFiles;

  @Parameter(name = "generatedSourcesFolder", property = "generatedSourcesFolder", defaultValue = PluginConstants.GENERATED_SOURCES_FOLDER)
  private String generatedSourcesFolder;

  /** The Spring Boot version to generate for, as {@code MAJOR} or {@code MAJOR.MINOR} (e.g. {@code 3.2}). */
  @Parameter(name = "springBootVersion", property = "spring-boot-version", defaultValue = "2")
  private String springBootVersion;

  @Parameter(name = "overwriteModel", property = "overwriteModel", defaultValue = "true")
  private Boolean overwriteModel;

  @Override
  public void execute() {
    final var processedGeneratedSourcesFolder = processGeneratedSourcesFolderName();
    addGeneratedSourcesToProject(processedGeneratedSourcesFolder);

    final var asyncApiGenerator = new AsyncApiGenerator(SpringBootVersion.parse(springBootVersion).getMajor(), overwriteModel, targetFolder, processedGeneratedSourcesFolder, project.getModel().getGroupId(), project.getBasedir());
    asyncApiGenerator.setArtifactResolver(new MavenSpecArtifactResolver(repositorySystem, repositorySession, remoteRepositories, project));

    asyncApiGenerator.processFileSpec(specFiles);
    addGeneratedResourcesToProject();
  }

  // The consumer binding properties must end up in the jar, next to the generated consumers.
  private void addGeneratedResourcesToProject() {
    final Path resources = targetFolder.toPath().resolve(TemplateFactory.BINDINGS_RESOURCES_FOLDER);
    if (Files.isDirectory(resources)) {
      final var resource = new Resource();
      resource.setDirectory(resources.toString());
      project.addResource(resource);
    }
  }

  private String processGeneratedSourcesFolderName() {
    if (generatedSourcesFolder.matches("[a-zA-Z\\d\\-]+")) {
      return generatedSourcesFolder + "/" + PluginConstants.GENERATED_SOURCES_API_GENERATOR_FOLDER;
    } else {
      throw new GeneratedSourceFolderException("Asyncapi", generatedSourcesFolder);
    }
  }

  private void addGeneratedSourcesToProject(final String processedGeneratedSourcesFolder) {
    final Path projectPath = targetFolder.toPath().resolve(processedGeneratedSourcesFolder);
    project.addCompileSourceRoot(projectPath.toString());
  }

}
