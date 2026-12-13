program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i: int8;
	s, t: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function similar(ch1, ch2: char): boolean;
begin
	if ch1 = ch2 then
		result := true
	else if (ch1 = 'l') and (ch2 = '1') then
		result := true
	else if (ch1 = 'o') and (ch2 = '0') then
		result := true
	else if (ch1 = '1') and (ch2 = 'l') then
		result := true
	else if (ch1 = '0') and (ch2 = 'o') then
		result := true
	else
		result := false;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);
	readln(t);

	i := 1;
	while (i <= n) and similar(s[i], t[i]) do inc(i);

	if i > n then
		writeln('Yes')
	else
		writeln('No');
end.
