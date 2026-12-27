program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, n, l, r, ans: int32;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);
		readln(s);

		ans := n;
		l := 1;
		for r := 1 to n do
			if s[r] = 'B' then
				l := r+1
			else if odd(r-l+1) then
				dec(ans);

		writeln(ans);

	end;
end.
