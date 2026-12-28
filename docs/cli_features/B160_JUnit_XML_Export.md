<!-- omit from toc -->
# Feature: JUnit XML Export

## Description

This feature adds the ability to export test results in JUnit XML format, which is widely supported by CI/CD systems and test reporting tools.

The JUnit XML format is a standard format for representing test results. It's commonly used in continuous integration systems like Jenkins, GitHub Actions, and GitLab CI. The format definition retained for `bbt` is [this one](https://github.com/testmoapp/junitxml).

- [Scenario: Test XML escaping with special characters](#scenario-test-xml-escaping-with-special-characters)
  - [Feature : Time Attribute (@Flaky results depends on execution time on the plafform)](#feature--time-attribute-flaky-results-depends-on-execution-time-on-the-plafform)
    - [Scenario: Time attributes are properly included at all levels](#scenario-time-attributes-are-properly-included-at-all-levels)
  - [Feature : System properties](#feature--system-properties)
    - [Scenario: properties are present and well-formed (platform values not tested)](#scenario-properties-are-present-and-well-formed-platform-values-not-tested)


## Command Line Interface

```bash
bbt --junit=output.xml [other_options] <test_files>
```

## XML Structure Mapping

| bbt Concept | JUnit XML Element |
|------------|------------------|
| Document | testsuites |
| Feature | testsuite |
| Scenario | testcase |
| Passed test | testcase (no child elements) |
| Failed test | testcase with failure element |
| Error test | testcase with error element |
| Skipped test | counted in the skipped attributes |

## References

- [Open Test Reporting](https://github.com/ota4j-team/open-test-reporting)
- [GitHub Actions JUnit Annotation](https://github.com/testmoapp/junitxml)

---

The `time` attributes are volatile: the `(ignoring time="[0-9.]+")` clause
masks the durations on both sides of the comparisons — digits and dots
between the quotes right after `time=`, nothing else. The integer
attributes (`tests`, `failures`, `errors`, `skipped`) stay checked.

## System properties

Each `testsuite` element contains a `<properties>` section with runtime
platform information gathered through the `sysinfo` library. Only
non-empty values (not `"Unknown"`) are included. The properties are:

| Property name | Source | Description |
|---------------|--------|-------------|
| `timestamp` | `Ada.Calendar.Formatting.Image` | Execution time in UTC (YYYY-MM-DD HH:MM:SS) |
| `os.name` | `Operating_System` | OS family (Linux, Windows, Darwin) |
| `os.version` | `OS_Version` | OS product version |
| `os.arch` | `Process_Architecture` | Process architecture |
| `os.native_arch` | `Native_Architecture` | Native machine architecture (only if different from `os.arch`) |
| `os.kernel` | `Kernel_Release` | Kernel release |
| `os.distribution.id` | `Distribution_Id` | Distribution ID (freedesktop.org) |
| `os.distribution.name` | `Distribution_Name` | Distribution name |
| `os.distribution.pretty` | `Distribution_Pretty_Name` | Full distribution name |
| `sysinfo.version` | `Version` | sysinfo library version |

**Note:** the actual values of these properties depend on the platform
and are **not verified** by the tests in this file — only their presence
and XML format are checked. Platform-specific value validation is out
of scope here.

## Scenario 1 : Basic file with only a single scenario

- Given there is no file `result.xml`
- Given the file `simple_test.md` containing
```markdown
# Scenario: Passing test
- When I run `./sut --version`
- Then output contains `version`
```

- When I run `./bbt --junit result.xml simple_test.md`

- Then I get no error
- And the file `result.xml` contains `<testsuites name="result" tests="1" failures="0" errors="0" skipped="0"`
- And  the file `result.xml` contains `<testsuite name="" tests="1" failures="0" errors="0" skipped="0"`
- And  the file `result.xml` contains `<properties>`
- And  the file `result.xml` contains `<testcase name="Passing test" classname=""`
- And  the file `result.xml` contains `</testsuites>`

## Feature : Skipped tests count

### Background
- Given there is no `file1` file
- Given there is no `file2` file
- Given the scenarios file `skipped_count_test.md`
```md
# Scenario: @Windows_Specific test
- When I run `./sut create file1.tmp`
- Then there is a `file1.tmp` file

# Scenario: OS Agnostic test
- When I run `./sut create file1.tmp`
- Then there is a `file1.tmp` file
```

## Scenario 1: both scenario are run

- Given there is no `all_results.xml` file

- When I successfully run `./bbt --junit all_results.xml skipped_count_test.md`

- Then file `all_results.xml` contains (ignoring time="[0-9.]+")
  ```
  <testsuites name="all_results" tests="2" failures="0" errors="0" skipped="0" time="1.23">
  ```

### Scenario 2 : one scenario is skipped

- Given there is no `windows_results.xml` file

- When I successfully run `./bbt --junit windows_results.xml --select @Windows_Specific skipped_count_test.md`

- Then file `windows_results.xml` contains (ignoring time="[0-9.]+")
  ```
  <testsuites name="windows_results" tests="2" failures="0" errors="0" skipped="1" time="1.23">
  ```

## Feature : xml robustness

The Feature and the Scenario name are included in the xml syntax, and so special character like " should be escaped.
(Those characters are called XML character entities, refer to https://www.tutorialspoint.com/xml/xml_character_entities.htm)

# Scenario: Test XML escaping with special characters

- Given there is no file `result2.xml`
- Given the file `escape_test.md` containing
```markdown
# Scenario: Title with Quotation mark " Ampersand & Greater and less than < > or Apostrophe '"
- When I run `./sut --version`
- Then output contains `version`
```

- When I run `./bbt --junit result2.xml escape_test.md`

- Then I get no error
- And the file `result2.xml` contains `<testsuites name="result2" tests="1" failures="0" errors="0" skipped="0"`
- And  the file `result2.xml` contains `<testcase name="Title with Quotation mark &quot; Ampersand &amp; Greater and less than &lt; &gt; or Apostrophe &apos;&quot;" classname=""`
- And  the file `result2.xml` contains `</testsuites>`

## Feature : Time Attribute (@Flaky results depends on execution time on the plafform)

This feature tests that timestamp fields are properly included in JUnit XML output at all levels.
This test is using sut capability to wait before returning according to a command line parameter thanks to the `delay` command.

### Scenario: Time attributes are properly included at all levels
- Given there is no file `time_attribute.xml`
- Given the file `time_attribute.md` containing
```md
# Feature: F1
## Scenario: S1
- When I run `./sut delay 0.1`
- Then I get no error

# Feature: F2
## Scenario: S2
- When I run `./sut delay 0.2`
- And  I run `./sut delay 0.4`
- Then I get no error
## Scenario: S3
- When I run `./sut delay 0.3`
- And  I run `./sut delay 0.5`
- Then I get no error
```

So that :
* total should be around 1.5s
* total F1 = total S1 = 0.1s
* total F2 = 1.4
* total S2 = 0.6
* total S3 = 0.8
FIXME: robustness fail when using '-'

- When I successfully run `./bbt --junit time_attribute.xml time_attribute.md`

- Then file `time_attribute.xml` matches `<testsuites .* time="1.[567][0-9]*">`
  Should be 1.5, but it seems that execution time outside steps varies from 0.02 to 0.2s across platforms and runs
- And  file `time_attribute.xml` matches ` *<testsuite .* time="1.[567][0-9]*">`
- And  file `time_attribute.xml` matches ` *<testcase name="S1" .* time="0.1[0-9]*"/>`
- And  file `time_attribute.xml` matches ` *<testcase name="S2" .* time="0.6[0-9]*"/>`
- And  file `time_attribute.xml` matches ` *<testcase name="S3" .* time="0.8[0-9]*"/>`

## Feature : System properties

Each `testsuite` contains a `<properties>` section with runtime platform
information. Only non-empty values are included (no `"Unknown"`).

### Scenario: properties are present and well-formed (platform values not tested)

- Given there is no file `props_test.xml`
- Given the file `props_test.md` containing
```markdown
# Scenario: A passing test
- When I run `./sut --version`
- Then output contains `version`
```

- When I successfully run `./bbt --junit props_test.xml props_test.md`

- Then file `props_test.xml` matches `.*<property name="timestamp" value="[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9] [0-9][0-9]:[0-9][0-9]:[0-9][0-9]"/>`
- And  file `props_test.xml` matches `.*<property name="os.name" value=".*"/>`
- And  file `props_test.xml` matches `.*<property name="os.arch" value=".*"/>`
- And  file `props_test.xml` matches `.*<property name="sysinfo.version" value=".*"/>`
