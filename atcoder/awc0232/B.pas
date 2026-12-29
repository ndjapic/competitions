program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, d, ans: int32;
	s, t, e: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);
	readln(t);
	setlength(e, n);

	ans := 0;
	for d := 1 to n-1 do begin

		for i := 1 to n do e[i] := s[i];

		for i := 1 to n-d do
			if s[i] = '1' then e[i+d] := '1';

		i := 1;
		while (i <= n) and (e[i] = t[i]) do inc(i);
		if i > n then inc(ans);

	end;

	writeln(ans);
end.
