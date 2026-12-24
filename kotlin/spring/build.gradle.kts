plugins {
	id("org.springframework.boot") version "4.2.+"
	id("io.spring.dependency-management") version "+"
	kotlin("jvm") version "2.5.+"
	kotlin("plugin.spring") version "2.5.+"
}

kotlin {
	val target = providers.gradleProperty("jvmTarget").getOrElse(JavaVersion.current().majorVersion)
	jvmToolchain(target.toInt())
}

group = "benchmark.spring-boot"
version = "0.0.1"

repositories {
	mavenCentral()
}

dependencies {
	implementation("org.springframework.boot:spring-boot-starter-web")
	implementation("com.fasterxml.jackson.module:jackson-module-kotlin")
	implementation("org.jetbrains.kotlin:kotlin-reflect")
}

tasks.bootJar {
	archiveFileName.set("server.jar")
}

dependencies { implementation("com.fasterxml.jackson.core:jackson-databind:2.20.1") }
