>>SOURCE FORMAT FREE
*> FizzBuzz, free format, lowercase.
identification division.
program-id. fizzbuzz.
data division.
working-storage section.
01 n      pic 999.
01 q      pic 999.
01 r3     pic 9.
01 r5     pic 9.
01 out-n  pic zz9.
procedure division.
    perform varying n from 1 by 1 until n > 15
        divide n by 3 giving q remainder r3
        divide n by 5 giving q remainder r5
        evaluate true
            when r3 = 0 and r5 = 0  display "FizzBuzz"
            when r3 = 0             display "Fizz"
            when r5 = 0             display "Buzz"
            when other
                move n to out-n
                display out-n
        end-evaluate
    end-perform
    stop run.
