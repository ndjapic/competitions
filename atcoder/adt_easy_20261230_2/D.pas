program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	SysUtils;
var
	n, i, a, b, x, y: int32;
	Line: string;
	s: TStringArray;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	x := 10000;
	y := 10000;

	for i := 1 to n do begin
		Readln(Line);
		s := Line.Split([' '], TStringSplitOptions.ExcludeEmpty);

		a := StrToInt(s[0]);
		b := StrToInt(s[1]);

		if s[2] = 'keep' then
			dec(x, b)
		else
			dec(x, a);
		dec(y, a);
	end;

	writeln(y - x);
end.
