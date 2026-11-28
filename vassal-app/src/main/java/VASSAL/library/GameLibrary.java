/*
 * Copyright (c) 2026 by The VASSAL Development Team
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Library General Public
 * License (LGPL) as published by the Free Software Foundation.
 *
 * This library is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
 * Library General Public License for more details.
 *
 * You should have received a copy of the GNU Library General Public
 * License along with this library; if not, copies are available
 * at http://www.opensource.org.
 */
package VASSAL.library;

import java.io.BufferedInputStream;
import java.io.Console;
import java.io.File;
import java.io.FileNotFoundException;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.MalformedURLException;
import java.net.URI;
import java.net.URISyntaxException;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.security.DigestInputStream;
import java.text.SimpleDateFormat;
import java.text.ParseException;
import java.time.Instant;
import java.util.Comparator;
import java.util.Collections;
import java.util.Date;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.LinkedList;
import java.util.Map;
import java.util.Map.Entry;
import java.util.NoSuchElementException;

import com.github.zafarkhaja.semver.Version;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.SerializationFeature;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;

import org.apache.hc.core5.http.HttpHeaders;
import org.apache.hc.core5.http.io.HttpClientResponseHandler;
import org.apache.hc.client5.http.classic.methods.HttpGet;
import org.apache.hc.client5.http.impl.classic.CloseableHttpClient;
import org.apache.hc.client5.http.impl.classic.HttpClients;

import VASSAL.Info;
import VASSAL.i18n.Resources;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Reads from the VASSAL game library and downloads its files.
 *
 */
public class GameLibrary {
  /** Logger instance */
  private static final Logger logger =
    LoggerFactory.getLogger(GameLibrary.class);

  /** The public API the library website uses. */
  protected static final String DEFAULT_API =
    "https://vassalengine.org/api/gls/v1"; //NON-NLS
  /** Date formats that we may try */
  protected static final String DATE_FORMAT = 
    "yyyy-MM-dd'T'HH:mm:ssX"; //NON-NLS
  /** Name of resource file to try to read the cache from */
  protected static final String RESOURCE_FILE =
    "/VASSAL/library/projects.json"; //NON-NLS
  /** Default maximum number of projects to get per query */
  private static final int MAX_PROJECTS = 100;
  private        final URL apiBase;

  /**
   * Constructor
   */
  public GameLibrary() throws MalformedURLException {
    this(DEFAULT_API);
  }

  /**
   * Constructor
   */
  public GameLibrary(String apiURL) throws MalformedURLException {    
    apiBase = new URL(apiURL);
  }

  /**
   * Append a path to a URL
   *
   * @param path The path to append to the base API url.  This is
   * assumed to not be encoded
   * @return The URL with the appended path.
   */
  protected URL appendPath(String path)
    throws URISyntaxException, MalformedURLException {
    final URI    uri      = apiBase.toURI();
    final String fullPath = uri.getPath() + "/" + path; //NON-NLS
    return new URL(new URI(uri.getScheme(),
                           uri.getHost(),
                           fullPath,
                           null).toASCIIString());
  }

  /**
   * For files - may contain spaces etc.
   */
  protected static URL encodeURL(URL url)
    throws URISyntaxException, MalformedURLException {
    return new URL(new URI(url.getProtocol(),
                           url.getHost(),
                           url.getPath(),
                           null).toASCIIString());
  }
  
  /**
   * Append a query to a URL. The query is assumed to be encoded
   *
   * @param url The URL
   * @param query The query to append
   * @return URL with query
   */
  protected static URL appendQuery(URL url, String query)
    throws URISyntaxException, MalformedURLException {
    if (query == null || query.isBlank())
      return url;
    return new URL(url.toString() + query);
  }

  /**
   * Parse a string as a date
   *
   * @param s String to parse
   * @return Date
   */
  protected static Date parseDate(String s) throws ParseException {
    // If we get null, empty string, or the string "null", return null
    if (s == null || s.isEmpty() || "null".equals(s))
      return null;

    return Date.from(Instant.parse(s));
  }

  /**
   * Format a date
   *
   * @param d Date to format
   * @return String containing the formatted date
   */
  protected static String formatDate(Date d) throws ParseException {
    return (new SimpleDateFormat(DATE_FORMAT)).format(d); 
  }

  /**
   * Do a GET request
   *
   * @param url Query
   * @param accept Mime-type to accept
   * @param handler Handler of the response.  Should return an object of type T 
   * @return Stream to read response from 
   */
  protected static <T> T getRequest(URL url, String accept,
                                  HttpClientResponseHandler<T> handler)
    throws IOException, URISyntaxException {
    
    final HttpGet get = new HttpGet(url.toURI());
    get.setHeader(HttpHeaders.USER_AGENT, "VASSAL"); //NON-NLS
    if (accept != null && !accept.isBlank()) 
      get.setHeader(HttpHeaders.ACCEPT, accept);

    try (
         CloseableHttpClient   client   = HttpClients.createDefault()) {
      return client.execute(get, response -> {
        final int code = response.getCode();
      
        if (code == 404) {
          throw new IOException(Resources.getString("LibraryBrowser.404", url)); //NON-NLS
        }
      
        if (code / 100 != 2)  {
          throw new IOException(Resources.getString("LibraryBrowser.bad_code",
                                                    url, code)); //NON-NLS
        }

        return handler.handleResponse(response);
      });
    }
  }

  /**
   * Retrieve a JSON object from a query
   *
   * @param url Query URL
   * @return JSON as a string
   */
  protected static String getJSON(URL url)
    throws IOException, URISyntaxException {
    return getRequest(url, "application/json", response -> { //NON-NLS
      return new String(response.getEntity().getContent().readAllBytes(), 
                        StandardCharsets.UTF_8);
    });
  }

  /**
   * Download a file from the web-server.  The download will check
   * that the recieved file has the expected length, and that the
   * checksum of the downloaded file matches that written in the
   * database.
   *
   * @param url  URL to download from
   * @param outname Name of output file
   * @param sha256 Check-sum to compare against
   * @param size Expected size of file
   */
  protected static void getFile(URL    url,
                                File   outname,
                                String sha256,
                                long   size)
    throws IOException, URISyntaxException {
    if (sha256 == null || sha256.isBlank())
      throw new IOException(Resources.getString("LibraryBrowser.missing_sha256")); //NON-NLS
    
    getRequest(url, null, response -> {
      MessageDigest digest = null;
      try {
        digest = MessageDigest.getInstance("SHA-256"); //NON-NLS
      }
      catch (NoSuchAlgorithmException e) {
        throw new IOException(Resources.getString("LibraryBrowser.missing_sha256_algorithm"));
      }
          
      try (InputStream  in  = new DigestInputStream(response.getEntity().getContent(), digest);
           OutputStream out = Files.newOutputStream(outname.toPath())) {
        final long read = in.transferTo(out);
      
        if (read != size)  {
          throw new IOException(Resources.getString("LibraryBrowser.inconsistent_read", //NON-NLS
                                                    read, size));
        }
      }
      
      // Check sha-256 against message digest
      final byte[] expect = HexFormat.of().parseHex(sha256);
      final byte[] got    = digest.digest();
      if (!MessageDigest.isEqual(expect, got)) {
        throw new IOException(Resources.getString("LibraryBrowser.inconsistent_checksum", //NON-NLS
                                                  sha256,
                                                  HexFormat.of().formatHex(got)));
      }
      return null;
    });
  }
  
  /**
   * Read in cached projects.  Try first to read from a file in the
   * VASSAL configuration directory.  If that does not exist, try to
   * read from a JAR resource.  If neither is found, return the date
   * of Epoch (1. of January, 1970) so that all retrieved modules are
   * considered newer than that date.
   *
   * @param ret Map to fill slug to project mapping into
   * @retun The latest date seen in the cache 
   */
  public Date readCachedProjects(Map<String, Project> ret)
    throws IOException, ParseException {
    final File         confDir = Info.getConfDir();
    final Path         path    = Path.of(confDir.getPath(),
                                         "projects.json"); //NON-NLS

    // Try opening file in the configuration directory
    try (InputStream in = new BufferedInputStream(Files.newInputStream(path))) {
      return readCachedProjects(in, ret);
    }
    catch (FileNotFoundException e) {
      logger.warn("Project cache not found in " + path);
    }
    catch (NoSuchElementException e) {
      logger.warn("A project in the cache is malformed: " + e
                  + ", trying from resources");
    }
    catch (ParseException e) {
      logger.warn("Failed to parse project cache: " + e
                  + ", trying from resource");
    }
    catch (IOException e) {
      logger.warn("Failed to read project cache: " + e
                  + ", trying from resource");
    }

    // If not in the configuration directory, try from resources
    try (InputStream in = new BufferedInputStream(GameLibrary.class.getResourceAsStream(RESOURCE_FILE))) {
      return readCachedProjects(in, ret);
    }
    catch (NoSuchElementException e) {
      logger.warn("A project in the cache is malformed: " + e
                  + ", re-populate from GLS");
    }
    catch (ParseException e) {
      logger.warn("Failed to parse project cache: " + e
                  + ", re-populate from GLS");
    }
    catch (IOException e) {
      logger.warn("Failed to read project cache: " + e
                  + ", re-populate from GLS");
    }
    
    // If no data found, update all projects updated after Epoch (1st
    // of January 1970, UTC).
    return new Date(0); // Epoch
  }
  
    
  /**
   * Read in cached projects from an input stream.
   *
   * @param input Stream
   * @param ret Map to fill slug to project mapping into
   * @retun The latest date seen in the cache 
   */
  public Date readCachedProjects(InputStream          input,
                                 Map<String, Project> ret)
    throws IOException, ParseException, NoSuchElementException {
    Date                       last    = new Date(0); // Epoch
    final ObjectMapper         mapper  = new ObjectMapper();
    final JsonNode             data    = mapper.readTree(input);
    final ArrayNode            array   = (ArrayNode)data;
    final Map<String, Project> read    = new LinkedHashMap<>();

    for (final JsonNode project : array) {
      final JsonNode slug    = project.get("slug");         //NON-NLS
      final JsonNode name    = project.get("name");         //NON-NLS
      final JsonNode date    = project.get("modified_at");  //NON-NLS
      final JsonNode title   = project.get("title");        //NON-NLS
      final JsonNode sort    = project.get("sort");         //NON-NLS

      // In case something is missing, fail and force a refresh from server. 
      if (slug  == null ||
          name  == null ||
          date  == null ||
          title == null ||
          sort  == null) {
        throw new NoSuchElementException("Missing key in project entry " +
                                         " slug=" + slug +
                                         " name=" + name +
                                         " modified_at=" + date +
                                         " title=" + title +
                                         " sort=" + sort);
      }
      
      final Date     pdate   = parseDate(date.asText());

          
      read.put(slug.asText(), new Project(name.asText().strip(),
                                          title.asText().strip(),
                                          sort.asText().strip(),
                                          pdate));
      if (pdate.after(last))
        last = pdate;
    }

    ret.putAll(read);
    
    // Return the last date seen 
    return last;
  }

  /**
   * Write cached projects to disk.  The cache is written to the users
   * Vassal configuration directory (e.g., ~/.VASSAL/projects.json on
   * Linux, ~/Library/Application Support/VASSAL/projects.json on MacOS,
   * %HOMEDRIVE%\Users\%USER%\AppData\Local\... on Windows).
   *
   * @param ret Map from slug to project to write to disk 
   */
  public void writeCachedProjects(Map<String, Project> ret) 
    throws IOException, ParseException {
    final File         confDir = Info.getConfDir();
    final Path         path    = Path.of(confDir.getPath(),
                                         "projects.json"); //NON-NLS
    final File         file    = path.toFile();
    // Make back-up before overwriting? 

    final ObjectMapper mapper  = new ObjectMapper();
    final ArrayNode    data    = mapper.createArrayNode();
    
    for (final String slug : ret.keySet()) {
      final Project     project = ret.get(slug);
      final ObjectNode  object  = mapper.createObjectNode();
      object.put("slug", slug);
      object.put("name",  project.getName());
      object.put("title", project.getTitle());
      object.put("sort",  project.getSort());
      object.put("modified_at", formatDate(project.getDate()));
      data.add(object);
    }

    mapper.enable(SerializationFeature.INDENT_OUTPUT);
    mapper.writeValue(file, data);
  }
  
  /**
   * Get the list of projects.  This retrieves all projects - not
   * already cached - as fast as possible (100 at a time).
   *
   * @return Mapping from slug to project. 
   */
  public Map<String, Project> getProjects()
    throws URISyntaxException,
           MalformedURLException,
           IOException,
           IllegalArgumentException,
           ParseException {
    return getProjects(-1);
  }
  
  /**
   * Get the list of projects.  This retrieves up to a maximum of
   * projects as fast as possible (100 at a time).
   *
   * @param max  The maximum number of entries to retrieve
   * @return Mapping from slug to project. 
   */
  public Map<String, Project> getProjects(int max)
    throws URISyntaxException,
           MalformedURLException,
           IOException,
           IllegalArgumentException,
           ParseException {
    return getProjects(max, MAX_PROJECTS);
  }
  
  /**
   * Get the list of projects.  This will get up to a maximum of
   * entries, or all if max=-1, at a speed of limit per query.
   *
   * @param max  The maximum number of entries to retrieve
   * @param limit The maximum number of entries to retrieve per query
   * @return Mapping from slug to project. 
   */
  public Map<String, Project> getProjects(int max, int limit)
    throws URISyntaxException,
           MalformedURLException,
           IOException,
           IllegalArgumentException,
           ParseException {
    final Map<String, Project> ret  = new LinkedHashMap<>();

    // Query with `sort_by=m` so that we get the last modified project
    // first.  We can then stop the query when we hit a date older
    // than the one we got from the cache.
    limit                       = Math.min(limit, MAX_PROJECTS);
    final URL          url      = appendPath("projects");      //NON-NLS
    final Date         mark     = readCachedProjects(ret);
    final ObjectMapper mapper   = new ObjectMapper();
    int                fetched  = 0;
    boolean            more     = true;
    JsonNode           next     =
      mapper.readTree("{\"next_page\":\"?limit=" + limit +     //NON-NLS
                      "&sort_by=m\"}").get("next_page");       //NON-NLS
    
    
    while ((max < 0 || fetched < max) && !next.isNull() && more) {
      final URL       nextUrl  = appendQuery(url, next.asText());
      final String    response = getJSON(nextUrl);
      final JsonNode  data     = mapper.readTree(response);
      final JsonNode  meta     = data.get("meta");                //NON-NLS
      final int       total    = meta.get("total").asInt();       //NON-NLS
      next                     = meta.get("next_page");           //NON-NLS
      final ArrayNode array    = (ArrayNode)data.get("projects"); //NON-NLS
      for (final JsonNode project : array) {
        final JsonNode slug    = project.get("slug");             //NON-NLS
        final JsonNode name    = project.get("name");             //NON-NLS
        final JsonNode date    = project.get("modified_at");      //NON-NLS
        final JsonNode game    = project.get("game");             //NON-NLS
        final JsonNode title   = game.get("title");               //NON-NLS
        final JsonNode sort    = game.get("title_sort_key");      //NON-NLS
        final Date     pdate   = parseDate(date.asText());
        fetched++;
        
        if (pdate.before(mark)) {
          more = false;
          break;
        }

        ret.put(slug.asText(), new Project(name.asText().strip(),
                                           title.asText().strip(),
                                           sort.asText().strip(),
                                           pdate));
        
        if (fetched >= total) 
          break;
        
      }
    }
    writeCachedProjects(ret);
      
    return ret;
  }

  /**
   * Get details of a single project.
   *
   * @param slug  Short identifier of the project
   * @param project Fill into this structure
   * @return the project after reading all the details. 
   */
  public Project getProject(String slug, Project project)
    throws URISyntaxException,
           MalformedURLException,
           IOException,
           ParseException {
    final URL          url       = appendPath("projects/" + slug);  //NON-NLS
    final String       response  = getJSON(url);
    final ObjectMapper mapper    = new ObjectMapper();
    final JsonNode     data      = mapper.readTree(response);
    final ArrayNode    packages  = (ArrayNode)data.get("packages"); //NON-NLS
    
    for (final JsonNode pack : packages) {
      final JsonNode  name   = pack.get("name");                    //NON-NLS
      final ArrayNode rels   = (ArrayNode)pack.get("releases");     //NON-NLS
      final Package   packge = new Package(name.asText());
      project.addPackage(packge);
      
      for (final JsonNode rel : rels) {
        final JsonNode  vers  = rel.get("version");                 //NON-NLS
        final ArrayNode fs    = (ArrayNode)rel.get("files");        //NON-NLS
        final Release release = new Release(Version.parse(vers.asText()));
        packge.addRelease(release);
        
        for (final JsonNode f : fs) {
          final JsonNode    fn = f.get("filename");                //NON-NLS
          final JsonNode    sh = f.get("sha256");                  //NON-NLS
          final JsonNode    re = f.get("requires");                //NON-NLS
          final JsonNode    da = f.get("published_at");            //NON-NLS
          final JsonNode    sz = f.get("size");                    //NON-NLS
          final JsonNode    ul = f.get("url");                     //NON-NLS
          final String      rq = (re.isNull() ? null :
                                  re.asText().replace(">= ", "")); //NON-NLS
          final Version     rv = rq == null ? null : Version.parse(rq);
          final LibraryFile lf = new LibraryFile(fn.asText(),
                                                 new URL(ul.asText()),
                                                 sz.asLong(),
                                                 sh.asText(),
                                                 parseDate(da.asText()),
                                                 release.getNumber(),
                                                 rv);
          release.addFile(lf);
        }
      }
    }
    
    return project;
  }

  /**
   * Download a single file from the library. Note, the file is first
   * written to a temporary file, and only after checking the file
   * size and checksum against what is in the database, do we move it
   * in place.
   *
   * @param file Database entry describing the file
   * @param outputDir Directory to place the file in
   * @return Pointer to downloaded file or null
   */
  public File downloadFile(LibraryFile file, File outputDir)
    throws IOException, URISyntaxException  {

    // Destination and temporary file
    final String fn     = file.getFileName();
    final File   target = new File(outputDir, fn);
    final File   tmp    = File.createTempFile(fn, ".part", outputDir); //NON-NLS

    try {
      final URL url = encodeURL(file.getURL());
      getFile(url, tmp, file.getChecksum(), file.getSize());

      try {
        Files.move(tmp.toPath(), target.toPath(),
                   StandardCopyOption.ATOMIC_MOVE,
                   StandardCopyOption.REPLACE_EXISTING);
      }
      catch (IOException e) {
        Files.move(tmp.toPath(), target.toPath(),
                   StandardCopyOption.REPLACE_EXISTING);
      }
      return target;
    }
    finally {
      Files.deleteIfExists(tmp.toPath());
    }
  }

  // _________________________________________________________________
  /**
   * Compare projects for sorting.
   */
  public interface ProjectsComparator
    extends Comparator<Entry<String, Project>> {

    /** Compare left and right */
    @Override
    int compare(Entry<String, Project> lhs,
                Entry<String, Project> rhs);
  }
  
  // -------------------------------------------------------------------
  public abstract static class AbstractDescendingProjectsComparator
    implements  ProjectsComparator {
    /** Compare left and right */
    @Override
    public int compare(Entry<String, Project> lhs,
                       Entry<String, Project> rhs) {
      return compareTo(rhs.getValue(), lhs.getValue());
    }

    /** Compare left and right */
    protected abstract int compareTo(Project p1, Project p2);
  }
  
  // -------------------------------------------------------------------
  public abstract static class AbstractAscendingProjectsComparator
    implements  ProjectsComparator {
    /** Compare left and right */
    @Override
    public int compare(Entry<String, Project> lhs,
                       Entry<String, Project> rhs) {
      return compareTo(lhs.getValue(), rhs.getValue());
    }

    /** Compare left and right */
    protected abstract int compareTo(Project p1, Project p2);
  }
  
  // -------------------------------------------------------------------
  /**
   * Compare projects based on the slug
   */
  public static ProjectsComparator getSlugComparator(boolean asc) {
    if (asc) 
      return new ProjectsComparator() {
        /** Compare left and right */
        @Override
        public int compare(Entry<String, Project> lhs,
                           Entry<String, Project> rhs) {
          return lhs.getKey().compareTo(rhs.getKey());
        }
      };

    return new ProjectsComparator() {
        /** Compare left and right */
      @Override
        public int compare(Entry<String, Project> lhs,
                           Entry<String, Project> rhs) {
        return rhs.getKey().compareTo(lhs.getKey());
      }
    };
  }
  
  // -------------------------------------------------------------------
  /**
   * Compare projects based on the game sort
   */
  public static ProjectsComparator getSortComparator(boolean asc) {
    if (asc)
      return new AbstractAscendingProjectsComparator() {
        /** Compare left and right */
        @Override
        protected int compareTo(Project lhs, Project rhs) {
          return lhs.getSort().compareTo(rhs.getSort());
        }
      };
    return new AbstractDescendingProjectsComparator() {
      /** Compare left and right */
      @Override
      protected int compareTo(Project lhs, Project rhs) {
        return lhs.getSort().compareTo(rhs.getSort());
      }
    };
  }
  
  // -------------------------------------------------------------------
  /**
   * Compare projects based on the game title
   */
  public static ProjectsComparator getTitleComparator(boolean asc) {
    if (asc) 
      return new AbstractAscendingProjectsComparator() {
        /** Compare left and right */
        @Override
        protected int compareTo(Project lhs, Project rhs) {
          return lhs.getTitle().compareTo(rhs.getTitle());
        }
      };
    return new AbstractDescendingProjectsComparator() {
      /** Compare left and right */
      @Override
      protected int compareTo(Project lhs, Project rhs) {
        return lhs.getTitle().compareTo(rhs.getTitle());
      }
    };
  }
  
  // -------------------------------------------------------------------
  /**
   * Compare projects based on the last modified date
   */
  public static ProjectsComparator getDateComparator(boolean asc) {
    if (asc) 
      return new AbstractAscendingProjectsComparator() {
        /** Compare left and right */
        @Override
        protected int compareTo(Project lhs, Project rhs) {
          return lhs.getDate().compareTo(rhs.getDate());
        }
      };
    return new AbstractDescendingProjectsComparator() {
      /** Compare left and right */
      @Override
      protected int compareTo(Project lhs, Project rhs) {
        return lhs.getDate().compareTo(rhs.getDate());
      }
    };
  }
  
  // -------------------------------------------------------------------
  public static Map<String, Project> sortProjects(Map<String, Project> map,
                                                  ProjectsComparator comparator) {
    final List<Entry<String, Project>> list = new LinkedList<>(map.entrySet());

    Collections.sort(list, comparator);

    final Map<String, Project> sorted = new LinkedHashMap<>();
    for (final Entry<String, Project> entry : list) {
      sorted.put(entry.getKey(), entry.getValue());
    }

    return sorted;
  }
  
  // _________________________________________________________________
  /**
   * Test program
   */
  public static void main(String[] args) {
    try {
      
      final GameLibrary          library  = new GameLibrary();
      // final StopWatch            sw       = new StopWatch();
      // sw.start();      
      final Map<String, Project> projects = library.getProjects(-1, 200);
      // sw.stop();
      
      for (final String key : projects.keySet()) {
        final Project project = projects.get(key);
        System.out.println(key + ": " + project); //NON-NLS
      }
      // System.out.println("Download took " + sw);

      final Console console = System.console();

      while (true) {
        final String slug = console.readLine("Select a project: "); //NON-NLS
        if (slug == null || slug.isBlank())
          break;
      
        final Project project = projects.get(slug);
        if (project == null)
          continue;
        
        library.getProject(slug, project);
        System.out.println(project);
      }
    }
    catch (Exception e) {
      System.out.println(e);
    }
  }
}
//
// EOF
//
