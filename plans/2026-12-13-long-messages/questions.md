# Long messages: open questions

Q12. Confirm the rules of part 1 added since the answers:

- R2: one notification for a long message, with its last block; a message whose rest was lost brings none, the author's next message brings its own.
- R7: a signed message whose rest was lost shows as signed, with the line of D9; a continuation without a valid signature is rejected as a bad signature.
- R9: a head whose rest never comes is deleted after 30 days, without the line.
- R9: a channel post without an author is completed by its continuation from any relay; only a message of the relay that delivered its head shows it as lost.
- R10: notes keep no length limit, and the alert of R11 is not shown in notes.

A: confirm (recommended). B: change, with a note.

Answered: Q1 (D7), Q4 (D9), Q5 (D10), Q6 (D11), Q7 (D13), Q8 (D14), Q10 (D15), Q11 (D16). Closed by D8: Q2 and Q3. Q9: the owner reviews the types in the committed code.
