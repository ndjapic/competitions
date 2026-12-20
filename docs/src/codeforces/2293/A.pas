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

		ans := 0;
		l := 1;
		for r := 2 to n+1 do
			if s[r] <> s[l] then
				l := r
			else if r-l = 1 then
				inc(ans);

		writeln(ans);

	end;
end.
