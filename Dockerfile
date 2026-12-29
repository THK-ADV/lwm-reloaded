FROM sbtscala/scala-sbt:eclipse-temurin-25.0.5.1_2_1.13.2_3.10.1
LABEL maintainer="alexander.dobrynin@th-koeln.de"

WORKDIR /lwm
COPY . .
RUN sbt stage
CMD target/universal/stage/bin/lwm-reloaded -Dconfig.file=conf/application-prod.conf