library("sendmailR")

sendmail(from="from@example.org",
         to="to1@example.org",
         subject="foo",
         msg="bar",
         control=list(transport="debug"))

sendmail(from="from@example.org",
         to=c("to1@example.org", "to2@example.org"),
         subject="foo",
         msg="bar",
         control=list(transport="debug"))

sendmail(from="from@example.org",
         to=c("to1@example.org", "to2@example.org"),
         cc="cc1@example.org",
         subject="foo",
         msg="bar",
         control=list(transport="debug"))

sendmail(from="from@example.org",
         to=c("to1@example.org", "to2@example.org"),
         cc="cc1@example.org",
         subject="foo",
         msg="bar",
         control=list(transport="debug"))

sendmail(from="from@example.org",
         to="to1@example.org",
         cc=c("cc1@example.org", "cc2@example.org"),
         subject="foo",
         msg="bar",
         control=list(transport="debug"))

sendmail(from="from@example.org",
         to="to1@example.org",
         bcc="bcc1@example.org",
         subject="foo",
         msg="bar",
         control=list(transport="debug"))

sendmail(from="from@example.org",
         to="to1@example.org",
         bcc=c("bcc1@example.org", "bcc2@example.org"),
         subject="foo",
         msg="bar",
         control=list(transport="debug"))

## Subject encoding
sendmail(from="from@example.org",
         to="to1@example.org",
         subject="K\u00f6ln",
         msg="bar",
         control=list(transport="debug"))

## Character MIME part encoding
sendmail(from="from@example.org",
         to="to1@example.org",
         subject="UTF-8 test",
         msg=mime_part(c("test", "tεst", "täst", "tëst", "的", "؈")),
         control=list(transport="debug"))

sendmail(from="from@example.org",
         to="to1@example.org",
         subject="UTF-8 test",
         msg=mime_part(c("test", "tεst", "täst", "tëst", "的", "؈"), flowed = TRUE),
         control=list(transport="debug"))

sendmail(from="from@example.org",
         to="to1@example.org",
         subject="latin1 test",
         msg=mime_part(iconv("täst", to = "latin1")),
         control=list(transport="debug"))

## Inline HMTL MIME part
sendmail(from="from@example.org",
         to="to1@example.org",
         subject="Simple inline HTML",
         msg=mime_part_html("a<br>b"),
         control=list(transport="debug"))

sendmail(from="from@example.org",
         to="to1@example.org",
         subject="Inline HTML from file",
         msg=mime_part_html(system.file("afm/MustRead.html", package = "grDevices")),
         control=list(transport="debug"))

## Display names in From, To, Cc, Bcc (issue #8)
rcpt_msg <- capture.output(
  mail_lines <- sendmail(
    from = '"Name Sender" <email@example.com>',
    to = c("Recipient One <rcpt1@example.com>", '"Recipient Two" <rcpt2@example.com>'),
    cc = '"CC, Name" <cc@example.com>',
    bcc = "BCC Name <bcc@example.com>",
    subject = "Display name test",
    msg = "bar",
    engine = "debug"
  ),
  type = "message"
)
stopifnot(
  identical(
    rcpt_msg,
    "Recipients: rcpt1@example.com, rcpt2@example.com, cc@example.com, bcc@example.com"
  ),
  any(mail_lines == 'From: "Name Sender" <email@example.com>'),
  any(mail_lines == 'To: Recipient One <rcpt1@example.com>, "Recipient Two" <rcpt2@example.com>'),
  any(mail_lines == 'Cc: "CC, Name" <cc@example.com>'),
  !any(grepl("^Bcc:", mail_lines))
)

if (requireNamespace("curl", quietly = TRUE)) {
  captured <- NULL
  suppressMessages(trace(
    curl::send_mail,
    tracer = quote({
      captured <<- list(mail_from = mail_from, mail_rcpt = mail_rcpt, message = message)
      stop("sendmailR_test_captured")
    }),
    print = FALSE,
    where = asNamespace("curl")
  ))

  tryCatch({
    from_cases <- c(
      "Name Sender <email@example.com>",
      '"Name Sender" <email@example.com>',
      '"Name Sender"<email@example.com>',
      '"Name <nick>" <email@example.com>',
      "<email@example.com>",
      "email@example.com"
    )
    for (frm in from_cases) {
      captured <- NULL
      tryCatch(
        sendmail(
          from = frm,
          to = c("Recipient One <rcpt1@example.com>", "rcpt2@example.com"),
          cc = '"CC Name" <cc@example.com>',
          bcc = "<bcc@example.com>",
          subject = "Display name curl test",
          msg = "bar",
          engine = "curl",
          control = list(smtpServer = "smtp://127.0.0.1:25")
        ),
        error = function(e) {
          if (!identical(conditionMessage(e), "sendmailR_test_captured")) stop(e)
        }
      )
      stopifnot(
        identical(captured$mail_from, "email@example.com"),
        identical(captured$mail_rcpt, c("rcpt1@example.com", "rcpt2@example.com", "cc@example.com", "bcc@example.com")),
        any(captured$message == paste0("From: ", frm))
      )
    }
  }, finally = suppressMessages(untrace(curl::send_mail, where = asNamespace("curl"))))
}
