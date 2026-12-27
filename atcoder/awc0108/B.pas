program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i: int32;
	m, j: int8;
	ch: char;
	t, s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	t := 'sayounara';
	m := length(t);

	for i := 1 to n do begin
		readln(s);

		j := 1;
		for ch in s do
			if (j <= m) and (ch = t[j]) then inc(j);

		if j > m then
			writeln('Yes')
		else
			writeln('No');
	end;
end.
