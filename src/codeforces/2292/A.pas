program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, l, a, b, ans: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function gcd(a, b: int32): int32;
begin
    if b = 0 then
        gcd := a
    else
        gcd := gcd(b, a mod b);
end;

function lcm(a, b: int32): int32;
begin
    lcm := a div gcd(a, b) * b;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(l, a, b);

		a := gcd(a, l);
		b := gcd(b, l);

		ans := l div lcm(a, b);
		writeln(ans);

	end;
end.
